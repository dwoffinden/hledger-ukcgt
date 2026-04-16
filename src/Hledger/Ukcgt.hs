{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneDeriving #-}

module Hledger.Ukcgt
  ( main,
    runApp,
    processTxn,
    CgtRow (..),
    TradeType (..),
    Options (..),
    OutputFormat (..),
    rowToLine,
    defaultAccountRegex,
    defaultFeesRegex,
    defaultStampDutyRegex,
  )
where

import Control.Monad (when)
import Control.Monad.Trans.Except (runExceptT)
import Data.Decimal (Decimal, roundTo)
import Data.List (find, intercalate, replicate, sortBy)
import Data.Maybe (fromMaybe, maybe)
import Data.Text (Text)
import qualified Data.Text as T (intercalate, isPrefixOf, pack, toUpper, unpack)
import qualified Data.Text.IO as TIO (putStrLn)
import Data.Time (Day)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Hledger.Data.Amount (amountsRaw)
import Hledger.Data.Types
  ( Amount,
    AmountCost (..),
    CommoditySymbol,
    MarketPrice,
    MixedAmount,
    Posting,
    Quantity,
    Transaction,
    acommodity,
    acost,
    aquantity,
    jtxns,
    paccount,
    pamount,
    tdate,
    tdescription,
    tpostings,
  )
import Hledger.Data.Valuation (PriceOracle, journalPriceOracle)
import Hledger.Query (Query (Acct), matchesAccount)
import Hledger.Read (readJournalFile)
import Hledger.Read.InputOptions (definputopts)
import Hledger.Utils.Regex (Regexp, reString, toRegexCI, toRegexCI')
import Options.Applicative
  ( Mod,
    Parser,
    ReadM,
    auto,
    eitherReader,
    execParser,
    flag,
    fullDesc,
    help,
    helper,
    info,
    internal,
    long,
    metavar,
    option,
    optional,
    short,
    showDefault,
    showDefaultWith,
    strOption,
    switch,
    value,
    (<**>),
    (<|>),
  )
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import Text.Printf
  ( FieldFormat (..),
    FieldFormatter,
    FormatAdjustment (..),
    FormatSign (..),
    PrintfArg (..),
    formatRealFloat,
    formatString,
    printf,
  )

-- Custom ReadM for Regexp from String
regexpReader :: ReadM Regexp
regexpReader = eitherReader $ toRegexCI . T.pack

-- Default account regex
defaultAccountRegex :: Regexp
defaultAccountRegex = toRegexCI' "^assets"

-- Default fees regex
defaultFeesRegex :: Regexp
defaultFeesRegex = toRegexCI' "^expenses:fees"

-- Default stamp duty regex
defaultStampDutyRegex :: Regexp
defaultStampDutyRegex = toRegexCI' "^expenses:taxes"

defaultSplitsRegex :: Regexp
defaultSplitsRegex = toRegexCI' "^equity:splits"

matchesIncomeOrEquity :: Text -> Bool
matchesIncomeOrEquity a = "equity" `T.isPrefixOf` a || "income" `T.isPrefixOf` a

-- 1. Configuration & CLI
data Options = Options
  { journalFile :: Maybe String,
    commodity :: Text,
    targetCurrency :: Text,
    accountRegex :: Regexp,
    feesAcctRegex :: Regexp,
    stampDutyAcctRegex :: Regexp,
    outputFormat :: OutputFormat,
    hledgerDebug :: Maybe Int
  }

-- | Output format for the CGT data.
data OutputFormat
  = -- | For https://cgtcalculator.com (Tab-separated)
    OutputWebCgtCalculator
  | -- | For https://github.com/KapJI/capital-gains-calculator (CSV --raw-file mode)
    OutputKapjiCgtCalc
  | -- | For https://github.com/mattjgalloway/cgtcalc
    OutputGallowayCgtCalc
  | -- | Dumps the internal representation
    OutputDebug
  deriving (Show, Eq)

-- Show the default value for a Hledger Regexp
showRegexDefault :: Mod f Regexp
showRegexDefault = showDefaultWith (T.unpack . reString)

opts :: Parser Options
opts =
  Options
    <$> optional
      ( strOption
          ( long "file"
              <> short 'f'
              <> help "Path to hledger journal (optional, defaults to LEDGER_FILE or ~/.hledger.journal)"
              <> metavar "JOURNAL_FILE"
          )
      )
    <*> ( T.pack
            <$> strOption
              ( long "commodity"
                  <> short 'c'
                  <> help "Commodity symbol (e.g. GOOG)"
                  <> metavar "SYMBOL"
              )
        )
    <*> ( T.pack
            <$> strOption
              ( long "target-currency"
                  <> help "Target currency for all calculations (e.g. GBP, default: £)"
                  <> value "£"
                  <> metavar "SYMBOL"
              )
        )
    <*> option
      regexpReader
      ( long "account"
          <> short 'a'
          <> help "Account regex for asset"
          <> value defaultAccountRegex
          <> showRegexDefault
          <> metavar "ACCOUNT_REGEX"
      )
    <*> option
      regexpReader
      ( long "fees"
          <> help "Regex for fees accounts"
          <> value defaultFeesRegex
          <> showRegexDefault
          <> metavar "FEES_REGEX"
      )
    <*> option
      regexpReader
      ( long "stamp-duty"
          <> help "Regex for stamp duty accounts"
          <> value defaultStampDutyRegex
          <> showRegexDefault
          <> metavar "TAX_REGEX"
      )
    <*> option
      outputFormatReader
      ( long "output"
          <> short 'o'
          <> help "Output format: cgtcalculator.com, cgt-calc, cgtcalc, debug (default: cgtcalculator.com)"
          <> value OutputWebCgtCalculator
      )
    <*> ( flag Nothing (Just 1) (long "debug" <> internal)
            <|> optional
              ( option
                  auto
                  ( long "debug"
                      <> help "Hledger debug level"
                      <> internal
                  )
              )
        )

outputFormatReader :: ReadM OutputFormat
outputFormatReader = eitherReader $ \s -> case s of
  "cgtcalculator.com" -> Right OutputWebCgtCalculator
  "cgt-calc" -> Right OutputKapjiCgtCalc
  "cgtcalc" -> Right OutputGallowayCgtCalc
  "debug" -> Right OutputDebug
  _ -> Left $ "Unknown output format: " ++ s

-- | Type of trade (Buy or Sell)
data TradeType = Buy | Sell
  deriving (Show, Eq)

-- | Format TradeType as a string for output.
formatTradeType :: OutputFormat -> TradeType -> String
formatTradeType _ Buy = "BUY"
formatTradeType _ Sell = "SELL"

-- 2. Data Structure for Calculator
-- https://cgtcalculator.com/instructions.htm
data CgtRow
  = TradeRow
      { trDate :: Day,
        trType :: TradeType,
        trCommodity :: Text,
        trQty :: Quantity,
        trPrice :: Quantity,
        trExpenses :: Quantity,
        trTax :: Quantity,
        trBalance :: Quantity,
        trNotes :: Text
      }
  | RestructuringRow
      { rrDate :: Day,
        rrCommodity :: Text,
        rrOldQty :: Quantity,
        rrNewQty :: Quantity
      }

instance Show CgtRow where
  show TradeRow {..} =
    printf
      ( "TradeRow {trDate = %s, trType = %s, trCommodity = %s, trQty = %.3f, trPrice = %.6f, "
          ++ "trExpenses = %.3f, trTax = %.3f, trBalance = %.3f, trNotes = %s}"
      )
      (show trDate)
      (show trType)
      (show trCommodity)
      trQty
      trPrice
      trExpenses
      trTax
      trBalance
      (show trNotes)
  show RestructuringRow {..} =
    printf
      "RestructuringRow {rrDate = %s, rrCommodity = %s, rrOldQty = %.4f, rrNewQty = %.4f}"
      (show rrDate)
      (show rrCommodity)
      rrOldQty
      rrNewQty

formatQty :: Quantity -> String
formatQty q = printf "%.4f" (realToFrac q :: Double)

deriving instance Eq FormatAdjustment

-- Allow using Quantity/Decimal in printf without losing precision.
instance PrintfArg Quantity where
  formatArg :: Quantity -> FieldFormatter
  formatArg q fmt@FieldFormat {..}
    | fmtChar `elem` ['f', 'F', 'g', 'G'] =
        let rounded = maybe q (\p -> roundTo (fromIntegral p) q) fmtPrecision
            -- Get the absolute string representation
            absStr = show $ abs rounded
            -- Handle sign
            signChar
              | q < 0 = "-"
              | otherwise = case fmtSign of
                  Just SignPlus -> "+"
                  Just SignSpace -> " "
                  Nothing -> ""
            -- Handle padding
            rawVal = signChar ++ absStr
            width = fromMaybe 0 fmtWidth
            paddingLen = max 0 (width - length rawVal)
            isZeroPad = fmtAdjust == Just ZeroPad
            isLeftAdjust = fmtAdjust == Just LeftAdjust
            padding = replicate paddingLen (if isZeroPad then '0' else ' ')
            -- For zero padding, the sign comes BEFORE the zeros
            formatted
              | isZeroPad = signChar ++ padding ++ absStr
              | isLeftAdjust = rawVal ++ padding
              | otherwise = padding ++ rawVal
         in formatString formatted (fmt {fmtChar = 's', fmtPrecision = Nothing})
    | otherwise = formatRealFloat (realToFrac q :: Double) fmt

-- | Helper to compute the restructuring factor from old and new quantities
restructuringFactor :: CgtRow -> Quantity
restructuringFactor (RestructuringRow {..}) = if rrOldQty > 0 then rrNewQty / rrOldQty else 0

-- Format the CgtRow into the required string format(s)
rowToLine :: OutputFormat -> CgtRow -> [Text]
rowToLine OutputWebCgtCalculator (TradeRow {..}) =
  [ T.pack $
      printf
        (intercalate "\t" ["%s", "%s", "%s", "%.4f", "%.4f", "%.4f", "%.4f"])
        (formatTradeType OutputWebCgtCalculator trType)
        (formatTime defaultTimeLocale "%d/%m/%Y" trDate)
        (T.unpack trCommodity)
        trQty
        trPrice
        trExpenses
        trTax
  ]
rowToLine OutputWebCgtCalculator rr@(RestructuringRow {..}) =
  let factor = restructuringFactor rr
   in [ T.pack $
          printf
            (intercalate "\t" ["R", "%s", "%s", "%.6f"])
            (formatTime defaultTimeLocale "%d/%m/%Y" rrDate)
            (T.unpack rrCommodity)
            factor
      ]
rowToLine OutputKapjiCgtCalc (TradeRow {..}) =
  let -- Cash flow row for cgt-calc
      -- For BUY: we transfer IN the total cost (positive quantity 1, price = cost)
      -- For SELL: we transfer OUT the proceeds (positive quantity 1, price = -proceeds)
      -- totalValue is (qty * price) as calculated in processTxn.
      -- Total external cash flow for BUY = netValue + fees + tax
      -- Total external cash flow for SELL = netValue - fees - tax
      -- Note that while the logic is configurable to use GBP/£ as the target currency, we
      -- hard-code GBP for cgt-calc output. We also always convert prices to GBP even though
      -- cgt-calc can do some conversion itself.
      -- TODO: add a flag to disable automatic currency conversion? Give cgt-calc our prices?
      cashAmount = case trType of
        Buy -> (trQty * trPrice) + trExpenses + trTax
        Sell -> -((trQty * trPrice) - trExpenses - trTax)
      cashRow =
        T.pack $
          printf
            "%s,TRANSFER,,1,%.8f,0.00,GBP"
            (formatTime defaultTimeLocale "%Y-%m-%d" trDate)
            cashAmount
      tradeRow =
        T.pack $
          printf
            "%s,%s,%s,%.3f,%.8f,%.4f,GBP"
            (formatTime defaultTimeLocale "%Y-%m-%d" trDate)
            (formatTradeType OutputKapjiCgtCalc trType)
            (T.unpack trCommodity)
            trQty
            trPrice
            (trExpenses + trTax)
   in case trType of
        Buy -> [cashRow, tradeRow]
        Sell -> [tradeRow, cashRow]
rowToLine OutputKapjiCgtCalc (RestructuringRow {..}) =
  [ T.pack $
      printf
        "%s,STOCK_SPLIT,%s,%.6f,0.00,0.00,GBP"
        (formatTime defaultTimeLocale "%Y-%m-%d" rrDate)
        (T.unpack rrCommodity)
        (rrNewQty - rrOldQty)
  ]
rowToLine OutputGallowayCgtCalc (TradeRow {..}) =
  [ T.pack $
      printf
        "%s %s %s %.4f %.8f %.4f"
        (formatTradeType OutputGallowayCgtCalc trType)
        (formatTime defaultTimeLocale "%d/%m/%Y" trDate)
        (T.unpack trCommodity)
        trQty
        trPrice
        (trExpenses + trTax)
  ]
rowToLine OutputGallowayCgtCalc rr@(RestructuringRow {..}) =
  let factor = restructuringFactor rr
   in if factor > 1
        then
          [ T.pack $
              printf
                "SPLIT %s %s %.6f"
                (formatTime defaultTimeLocale "%d/%m/%Y" rrDate)
                (T.unpack rrCommodity)
                factor
          ]
        else
          [ T.pack $
              printf
                "UNSPLIT %s %s %.6f"
                (formatTime defaultTimeLocale "%d/%m/%Y" rrDate)
                (T.unpack rrCommodity)
                (1 / factor)
          ]
rowToLine OutputDebug row = [T.pack $ show row]

-- 3. Main Execution
main :: IO ()
main = execParser (info (opts <**> helper) fullDesc) >>= runApp TIO.putStrLn

runApp :: (Text -> IO ()) -> Options -> IO ()
runApp outputFn opts@Options {..} = do
  -- Determine journal file
  journalPath <- case journalFile of
    Just path -> return path
    Nothing -> do
      mledgerFile <- lookupEnv "LEDGER_FILE"
      case mledgerFile of
        Just path -> return path
        Nothing -> do
          home <- getHomeDirectory
          let defaultPath = home </> ".hledger.journal"
          exists <- doesFileExist defaultPath
          if exists
            then return defaultPath
            else die "Could not find a journal file. Please specify one with -f, set LEDGER_FILE, or create ~/.hledger.journal."

  -- Load Journal
  jRes <- runExceptT $ readJournalFile definputopts journalPath
  journal <- either (die . show) return jRes
  -- Build Price Oracle (Process P directives)
  let oracle = journalPriceOracle True journal
      relevantTxns = sortBy (\a b -> compare (tdate a) (tdate b)) $ jtxns journal
      (_, rows) = foldl (processTxn oracle opts) (0, []) relevantTxns
  -- Output
  let outputRows = concatMap (rowToLine outputFormat) (reverse rows)
  mapM_ outputFn outputRows

amountHasCommodity :: CommoditySymbol -> Amount -> Bool
amountHasCommodity comm amt = acommodity amt == comm

postingAmounts :: Posting -> [Amount]
postingAmounts = amountsRaw . pamount

-- 4. Transaction Processor
processTxn :: PriceOracle -> Options -> (Quantity, [CgtRow]) -> Transaction -> (Quantity, [CgtRow])
processTxn oracle Options {..} (currentBal, rows) t =
  -- Convert an Amount to the target currency using the oracle
  let toTarget :: Amount -> Quantity
      toTarget amt = case oracle (tdate t, acommodity amt, Just targetCurrency) of
        Just (_, rate) -> aquantity amt * rate
        Nothing -> if amountHasCommodity targetCurrency amt then aquantity amt else 0

      targetAcct = Acct accountRegex
      -- A. Identify the Asset Posting (The Share Change)
      assetPostings :: [Posting]
      assetPostings =
        filter
          ( \p ->
              matchesAccount targetAcct (paccount p)
                && any (amountHasCommodity commodity) (amountsRaw $ pamount p)
          )
          (tpostings t)
      netChange :: Quantity
      netChange =
        sum $
          map
            (sum . map aquantity . filter (amountHasCommodity commodity) . postingAmounts)
            assetPostings
      newBal :: Quantity
      newBal = currentBal + netChange
      -- B. Identify Value
      -- Try to get value from @ or @@ on the asset posting
      valueFromCost :: Maybe Quantity
      valueFromCost =
        case assetPostings of
          [p] ->
            do
              assetAmount <- find (amountHasCommodity commodity) (postingAmounts p)
              cost <- acost assetAmount
              return $ case cost of
                TotalCost costAmt -> abs $ toTarget costAmt
                UnitCost costAmt -> toTarget costAmt * abs netChange
          _ -> Nothing -- No single asset posting, or multiple. Fallback.

      -- Identify fees in target currency
      feesAcct = Acct feesAcctRegex
      feePostings :: [Posting]
      feePostings = filter (matchesAccount feesAcct . paccount) (tpostings t)
      totalFees :: Quantity
      totalFees = abs $ sum $ map toTarget (concatMap postingAmounts feePostings)

      -- Identify stamp duty in target currency
      stampDutyAcct = Acct stampDutyAcctRegex
      stampDutyPostings :: [Posting]
      stampDutyPostings = filter (matchesAccount stampDutyAcct . paccount) (tpostings t)
      totalStampDuty :: Quantity
      totalStampDuty = abs $ sum $ map toTarget (concatMap postingAmounts stampDutyPostings)

      -- Fallback: get value from balancing postings
      balancingPostings :: [Posting]
      balancingPostings =
        [ p
        | p <- tpostings t,
          p `notElem` assetPostings,
          p `notElem` feePostings,
          p `notElem` stampDutyPostings
        ]
      valueFromBalancingPostings :: Quantity
      valueFromBalancingPostings =
        abs $ sum $ map toTarget (concatMap postingAmounts balancingPostings)

      totalValue :: Quantity
      totalValue = fromMaybe valueFromBalancingPostings valueFromCost

      -- Heuristics for Event Type
      isIncomeOrEquity = any (matchesIncomeOrEquity . paccount) (tpostings t)
      isSplit = any (matchesAccount (Acct defaultSplitsRegex) . paccount) (tpostings t)

      -- D. Create the new row based on transaction type
      maybeNewRow :: Maybe CgtRow
      maybeNewRow
        -- 1. Split / Consolidation (Quantity changes, no value change)
        | isSplit = Just $ RestructuringRow (tdate t) commodity currentBal newBal
        -- 2. Spin-off / Grant (Positive Change, No Cash Cost)
        | netChange > 0 && totalValue < 0.01 && isIncomeOrEquity =
            let mktPrice = getMarketValue oracle (tdate t) commodity targetCurrency
             in Just $
                  TradeRow
                    (tdate t)
                    Buy
                    commodity
                    netChange
                    mktPrice
                    totalFees
                    totalStampDuty
                    newBal
                    "Spin-off/Grant (Mkt Val Est)"
        -- 3. Standard Buy (Positive Change, Paid Cash)
        | netChange > 0 =
            let price =
                  if netChange /= 0
                    then case valueFromCost of
                      Just _ -> totalValue / netChange -- Value from @/@@ is pre-fees
                      Nothing -> (totalValue - totalFees - totalStampDuty) / netChange
                    else 0
             in Just $
                  TradeRow
                    (tdate t)
                    Buy
                    commodity
                    netChange
                    price
                    totalFees
                    totalStampDuty
                    newBal
                    (tdescription t)
        -- 4. Standard Sell (Negative Change)
        | netChange < 0 =
            let price = if netChange /= 0 then totalValue / abs netChange else 0
             in Just $
                  TradeRow
                    (tdate t)
                    Sell
                    commodity
                    (abs netChange)
                    price
                    totalFees
                    totalStampDuty
                    newBal
                    (tdescription t)
        -- 5. Fallback (ignore)
        | otherwise = Nothing
   in if null assetPostings
        then (currentBal, rows)
        else maybe (currentBal, rows) (\newRow -> (newBal, newRow : rows)) maybeNewRow

-- Get Price from Oracle, or 0
-- N.B. PriceOracle = (Day, CommoditySymbol, Maybe CommoditySymbol) -> Maybe (CommoditySymbol, Quantity)
getMarketValue :: PriceOracle -> Day -> CommoditySymbol -> CommoditySymbol -> Quantity
getMarketValue oracle date comm target =
  maybe 0 snd $ oracle (date, comm, Just target)
