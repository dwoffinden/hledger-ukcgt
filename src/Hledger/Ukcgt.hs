{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hledger.Ukcgt
  ( main,
    runApp,
    extractJournalRows,
    readJournalRows,
    processTxn,
    rebaseSplits,
    CgtRow (..),
    TradeType (..),
    Options (..),
    OutputFormat (..),
    rowToLine,
    defaultAccountQuery,
    defaultAccountQueryText,
    parseAccountQuery,
    defaultFeesRegex,
    defaultStampDutyRegex,
  )
where

import Control.Monad.Trans.Except (runExceptT)
import Data.Decimal (Decimal, DecimalRaw (..), roundTo)
import Data.List (find, intercalate, replicate, sortBy)
import Data.Maybe (fromMaybe, maybe)
import Data.Text (Text)
import qualified Data.Text as T (dropWhileEnd, intercalate, isPrefixOf, pack, toUpper, unpack)
import qualified Data.Text.IO as TIO (putStrLn)
import Data.Time (Day, fromGregorian)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Hledger.Data.Amount (amountsRaw)
import Hledger.Data.Journal (journalPostingsAddAccountTags)
import Hledger.Data.Types
  ( Amount,
    AmountCost (..),
    CommoditySymbol,
    Journal,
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
import Hledger.Query
  ( Query (Acct),
    matchesAccount,
    matchesPosting,
    matchesQuery,
    parseQuery,
    queryIsDateOrDate2,
  )
import Hledger.Read (readJournalFile)
import Hledger.Read.InputOptions (definputopts)
import Hledger.Ukcgt.Calc (renderTextReport)
import Hledger.Ukcgt.Printf ()
import Hledger.Ukcgt.Types (CgtRow (..), TradeType (..), restructuringFactor)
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
import Text.Printf (printf)

-- Custom ReadM for Regexp from String
regexpReader :: ReadM Regexp
regexpReader = eitherReader $ toRegexCI . T.pack

-- | Default hledger query selecting taxable asset accounts while excluding UK tax-exempt wrappers.
defaultAccountQueryText :: Text
defaultAccountQueryText = "acct:^assets not:acct:\\b(ISA|LISA|JISA|SIPP|pension)\\b"

-- | Compiled default 'Query' corresponding to 'defaultAccountQueryText'.
defaultAccountQuery :: Query
defaultAccountQuery =
  either error id $ parseAccountQuery defaultAccountQueryText

-- | Parse an account regex or compound hledger query for '--account',
-- rejecting date filters and unsupported query options.
parseAccountQuery :: Text -> Either String Query
parseAccountQuery rawText = do
  (q, qopts) <- parseQuery (fromGregorian 2000 1 1) rawText
  check q qopts
  where
    check q qopts
      | not (null qopts) =
          Left "Unsupported query option in --account (e.g. inacct:)."
      | matchesQuery queryIsDateOrDate2 q =
          Left "Date filters (date:/date2:) are not supported in --account because UK CGT requires full transaction history to compute Section 104 pools."
      | otherwise = Right q

accountQueryReader :: ReadM Query
accountQueryReader = eitherReader (parseAccountQuery . T.pack)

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
    accountQuery :: Query,
    feesAcctRegex :: Regexp,
    stampDutyAcctRegex :: Regexp,
    outputFormat :: OutputFormat,
    hledgerDebug :: Maybe Int
  }

-- | Output format for the CGT data.
data OutputFormat
  = -- | Native UK CGT plain-text calculation report
    OutputText
  | -- | For https://cgtcalculator.com (Tab-separated)
    OutputWebCgtCalculator
  | -- | For https://github.com/cgt-calc/capital-gains-calculator (CSV --raw-file mode)
    OutputKapjiCgtCalc
  | -- | For https://github.com/mattjgalloway/cgtcalc and https://github.com/LateGenXer/finance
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
      accountQueryReader
      ( long "account"
          <> short 'a'
          <> help "Account regex or hledger query for taxable assets"
          <> value defaultAccountQuery
          <> showDefaultWith (const (T.unpack defaultAccountQueryText))
          <> metavar "ACCOUNT_QUERY"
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
          <> help "Output format: text, cgtcalculator.com, cgt-calc, cgtcalc, debug (default: text)"
          <> value OutputText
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
  "text" -> Right OutputText
  "cgtcalculator.com" -> Right OutputWebCgtCalculator
  "cgt-calc" -> Right OutputKapjiCgtCalc
  "cgtcalc" -> Right OutputGallowayCgtCalc
  "debug" -> Right OutputDebug
  _ -> Left $ "Unknown output format: " ++ s

-- | Format TradeType as a string for output.
formatTradeType :: OutputFormat -> TradeType -> String
formatTradeType _ Buy = "BUY"
formatTradeType _ Sell = "SELL"

-- | Format share quantity for cgtcalculator.com with at least 4 decimal places
-- and up to 8 decimal places when fractional units require finer precision.
formatWebQty :: Quantity -> String
formatWebQty q
  | roundTo 4 q == q = printf "%.4f" q
  | otherwise = T.unpack . T.dropWhileEnd (== '0') . T.pack $ printf "%.8f" q

-- | Pre-rebase all 'TradeRow' quantities and unit prices into post-restructuring units,
-- removing 'RestructuringRow's.
--
-- Required for 'OutputWebCgtCalculator' because cgtcalculator.com truncates R-rebased
-- share counts to whole integers (destroying fractional pre-split shares) and allows
-- at most one R row per stock.
rebaseSplits :: [CgtRow] -> [CgtRow]
rebaseSplits = snd . foldr step (1, [])
  where
    step :: CgtRow -> (Rational, [CgtRow]) -> (Rational, [CgtRow])
    step RestructuringRow {..} (cumFactor, acc)
      | rrOldQty > 0 && rrNewQty > 0 =
          let factor = toRational rrNewQty / toRational rrOldQty
           in (cumFactor * factor, acc)
      | otherwise = (cumFactor, acc)
    step row@TradeRow {..} (cumFactor, acc)
      | cumFactor == 1 = (cumFactor, row : acc)
      | otherwise =
          let qtyRat = toRational trQty * cumFactor
              balRat = toRational trBalance * cumFactor
              grossRat = toRational trGrossAmount
              priceRat = if qtyRat /= 0 then grossRat / qtyRat else 0
              rebasedRow =
                row
                  { trQty = roundTo 8 (fromRational qtyRat),
                    trPrice = roundTo 8 (fromRational priceRat),
                    trBalance = roundTo 8 (fromRational balRat)
                  }
           in (cumFactor, rebasedRow : acc)

-- Format the CgtRow into the required string format(s)
rowToLine :: OutputFormat -> CgtRow -> [Text]
rowToLine OutputText _ = [] -- OutputText is rendered across all rows via renderTextReport
rowToLine OutputWebCgtCalculator (TradeRow {..}) =
  [ T.pack $
      printf
        (intercalate "\t" ["%s", "%s", "%s", "%s", "%.8f", "%.4f", "%.4f"])
        (formatTradeType OutputWebCgtCalculator trType)
        (formatTime defaultTimeLocale "%d/%m/%Y" trDate)
        (T.unpack trCommodity)
        (formatWebQty trQty)
        trPrice
        trExpenses
        trTax
  ]
rowToLine OutputWebCgtCalculator RestructuringRow {} = [] -- Pre-rebased via rebaseSplits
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
      -- Pre-round quantity, price, and fees to match the exact decimal precisions
      -- formatted on the BUY/SELL line below (%.3f, %.8f, %.4f). cgt-calc computes
      -- the cash balance change from those formatted CSV fields and errors if a BUY
      -- leaves a negative broker balance (even by sub-penny amounts like -0.00006
      -- when unit prices have repeating decimals, or -8.0E-10 when a 3-dp quantity
      -- multiplied by an 8-dp price produces an 11-dp product). Because roundedQty
      -- has 3 decimal places and roundedPrice has 8 decimal places, cashAmount has
      -- up to 11 decimal places, and %f prints its exact inherent precision.
      roundedQty = roundTo 3 trQty
      roundedPrice = roundTo 8 trPrice
      roundedFees = roundTo 4 (trExpenses + trTax)
      cashAmount = case trType of
        Buy -> (roundedQty * roundedPrice) + roundedFees
        Sell -> -((roundedQty * roundedPrice) - roundedFees)
      cashRow =
        T.pack $
          printf
            "%s,TRANSFER,,1,%f,0.00,GBP"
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

  -- Load Journal & Extract Rows
  chronologicalRows <- readJournalRows journalPath opts >>= either die return
  -- Output
  outputRows <- case outputFormat of
    OutputText -> either die return (renderTextReport commodity targetCurrency chronologicalRows)
    OutputWebCgtCalculator ->
      return $ concatMap (rowToLine outputFormat) (rebaseSplits chronologicalRows)
    OutputKapjiCgtCalc ->
      return $
        "Date,Action,Symbol,Quantity,Price,Fees,Currency"
          : concatMap (rowToLine outputFormat) chronologicalRows
    _ -> return $ concatMap (rowToLine outputFormat) chronologicalRows
  mapM_ outputFn outputRows

-- | Extract chronological 'CgtRow's from a parsed hledger 'Journal'.
extractJournalRows :: Options -> Journal -> [CgtRow]
extractJournalRows opts rawJournal =
  let journal = journalPostingsAddAccountTags rawJournal
      oracle = journalPriceOracle True journal
      relevantTxns = sortBy (\a b -> compare (tdate a) (tdate b)) $ jtxns journal
      (_, rows) = foldl (processTxn oracle opts) (0, []) relevantTxns
   in reverse rows

-- | Read a journal file from disk and extract chronological 'CgtRow's.
readJournalRows :: FilePath -> Options -> IO (Either String [CgtRow])
readJournalRows journalPath opts = do
  jRes <- runExceptT $ readJournalFile definputopts journalPath
  return $ fmap (extractJournalRows opts) jRes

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

      -- A. Identify the Asset Posting (The Share Change)
      assetPostings :: [Posting]
      assetPostings =
        filter
          ( \p ->
              matchesPosting accountQuery p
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
                grossAmount = mktPrice * netChange
             in Just $
                  TradeRow
                    (tdate t)
                    Buy
                    commodity
                    netChange
                    mktPrice
                    grossAmount
                    totalFees
                    totalStampDuty
                    newBal
                    "Spin-off/Grant (Mkt Val Est)"
        -- 3. Standard Buy (Positive Change, Paid Cash)
        | netChange > 0 =
            let grossAmount = case valueFromCost of
                  Just _ -> totalValue -- Value from @/@@ is pre-fees
                  Nothing -> totalValue - totalFees - totalStampDuty
                price = if netChange /= 0 then grossAmount / netChange else 0
             in Just $
                  TradeRow
                    (tdate t)
                    Buy
                    commodity
                    netChange
                    price
                    grossAmount
                    totalFees
                    totalStampDuty
                    newBal
                    (tdescription t)
        -- 4. Standard Sell (Negative Change)
        | netChange < 0 =
            let grossAmount = totalValue
                price = if netChange /= 0 then grossAmount / abs netChange else 0
             in Just $
                  TradeRow
                    (tdate t)
                    Sell
                    commodity
                    (abs netChange)
                    price
                    grossAmount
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
