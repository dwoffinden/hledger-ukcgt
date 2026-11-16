{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hledger.Ukcgt
  ( main,
    runApp,
    extractJournalRows,
    extractJournalPortfolio,
    readJournalRows,
    readJournalPortfolio,
    resolveCommodities,
    isCurrencyCommodity,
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
import Data.Char (GeneralCategory (CurrencySymbol), generalCategory, isAsciiUpper)
import qualified Data.Currency as DC
import Data.Decimal (roundTo)
import Data.List (foldl', intercalate, nub, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T (all, any, dropWhileEnd, isPrefixOf, null, pack, strip, toUpper, unpack)
import qualified Data.Text.IO as TIO (putStrLn)
import Data.Time (Day, fromGregorian)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Hledger.Data.Amount (amountsRaw)
import qualified Hledger.Data.Currency as HC
import Hledger.Data.Journal (journalPostingsAddAccountTags)
import Hledger.Data.Types
  ( Amount,
    AmountCost (..),
    CommoditySymbol,
    Journal,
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
import Hledger.Ukcgt.Calc (renderPortfolioTextReport)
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
    many,
    metavar,
    option,
    optional,
    short,
    showDefaultWith,
    strOption,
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

isoAndHledgerCurrencyCodes :: Set Text
isoAndHledgerCurrencyCodes =
  Set.fromList $
    "GBX"
      : [T.pack (show (DC.alpha c)) | c <- DC.currencies]
      ++ [T.toUpper code | (_, code, _) <- HC.currencies, not (T.null code)]

nonTickerCurrencySymbols :: Set Text
nonTickerCurrencySymbols =
  Set.fromList
    [ sym
    | (_, _, sym) <- HC.currencies,
      not (T.null sym),
      not (T.all isAsciiUpper sym)
    ]

-- | Determine whether a commodity symbol represents a currency (rather than a
-- chargeable investment asset) for automatic commodity discovery.
--
-- Checks the configured target currency, Unicode currency symbols ('£', '$', '€', ...),
-- all ISO-4217 codes from @currency-codes@, @hledger@ currency codes and non-uppercase
-- currency symbols ('kr', 'zł', ...), and UK pence ('GBX' / 'GBp').
isCurrencyCommodity :: Text -> CommoditySymbol -> Bool
isCurrencyCommodity targetCurr comm =
  let stripped = T.strip comm
      upper = T.toUpper stripped
   in T.null stripped
        || stripped == targetCurr
        || upper == T.toUpper targetCurr
        || T.any (\ch -> generalCategory ch == CurrencySymbol) stripped
        || Set.member upper isoAndHledgerCurrencyCodes
        || Set.member stripped nonTickerCurrencySymbols

-- 1. Configuration & CLI
data Options = Options
  { journalFile :: Maybe String,
    commodities :: [Text],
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
    <*> many
      ( T.pack
          <$> strOption
            ( long "commodity"
                <> short 'c'
                <> help "Commodity symbol to include (repeatable; defaults to all non-currency commodities in matched accounts)"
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
rebaseSplits = snd . foldr step (Map.empty, [])
  where
    step :: CgtRow -> (Map CommoditySymbol Rational, [CgtRow]) -> (Map CommoditySymbol Rational, [CgtRow])
    step RestructuringRow {..} (factors, acc)
      | rrOldQty > 0 && rrNewQty > 0 =
          let factor = toRational rrNewQty / toRational rrOldQty
              prev = Map.findWithDefault 1 rrCommodity factors
           in (Map.insert rrCommodity (prev * factor) factors, acc)
      | otherwise = (factors, acc)
    step row@TradeRow {..} (factors, acc) =
      let cumFactor = Map.findWithDefault 1 trCommodity factors
       in if cumFactor == 1
            then (factors, row : acc)
            else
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
               in (factors, rebasedRow : acc)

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

  -- Load Journal & Extract Portfolio
  (resolvedComms, chronologicalRows) <- readJournalPortfolio journalPath opts >>= either die return
  -- Output
  outputRows <- case outputFormat of
    OutputText ->
      either die return (renderPortfolioTextReport resolvedComms targetCurrency chronologicalRows)
    OutputWebCgtCalculator ->
      return $ concatMap (rowToLine outputFormat) (rebaseSplits chronologicalRows)
    OutputKapjiCgtCalc ->
      return $
        "Date,Action,Symbol,Quantity,Price,Fees,Currency"
          : concatMap (rowToLine outputFormat) chronologicalRows
    _ -> return $ concatMap (rowToLine outputFormat) chronologicalRows
  mapM_ outputFn outputRows

-- | Resolve the target commodities to calculate for a 'Journal':
-- returns explicit '-c' symbols (deduplicated in CLI order) if given,
-- or auto-discovers all non-currency commodities on postings matching 'accountQuery'.
resolveCommodities :: Options -> Journal -> [CommoditySymbol]
resolveCommodities Options {..} rawJournal =
  let journal = journalPostingsAddAccountTags rawJournal
      requested = nub [c | c <- commodities, not (T.null c)]
   in if not (null requested)
        then requested
        else
          Set.toAscList $
            Set.fromList
              [ sym
              | txn <- jtxns journal,
                p <- tpostings txn,
                matchesPosting accountQuery p,
                amt <- postingAmounts p,
                let sym = acommodity amt,
                not (isCurrencyCommodity targetCurrency sym)
              ]

-- | Extract resolved target commodities and chronological 'CgtRow's from a parsed 'Journal'.
extractJournalPortfolio :: Options -> Journal -> ([CommoditySymbol], [CgtRow])
extractJournalPortfolio opts rawJournal =
  let journal = journalPostingsAddAccountTags rawJournal
      resolvedComms = resolveCommodities opts journal
      optsResolved = opts {commodities = resolvedComms}
      oracle = journalPriceOracle True journal
      relevantTxns = sortBy (\a b -> compare (tdate a) (tdate b)) $ jtxns journal
      step (bals, revAcc) txn =
        let (bals', newRows) = processTxnStep oracle optsResolved bals txn
         in (bals', reverse newRows ++ revAcc)
      (_, revRows) =
        if null resolvedComms
          then (Map.empty, [])
          else foldl' step (Map.empty, []) relevantTxns
   in (resolvedComms, reverse revRows)

-- | Extract chronological 'CgtRow's from a parsed hledger 'Journal'.
extractJournalRows :: Options -> Journal -> [CgtRow]
extractJournalRows opts rawJournal = snd (extractJournalPortfolio opts rawJournal)

-- | Read a journal file from disk and extract resolved commodities + chronological 'CgtRow's.
readJournalPortfolio :: FilePath -> Options -> IO (Either String ([CommoditySymbol], [CgtRow]))
readJournalPortfolio journalPath opts = do
  jRes <- runExceptT $ readJournalFile definputopts journalPath
  return $ fmap (extractJournalPortfolio opts) jRes

-- | Read a journal file from disk and extract chronological 'CgtRow's.
readJournalRows :: FilePath -> Options -> IO (Either String [CgtRow])
readJournalRows journalPath opts = fmap snd <$> readJournalPortfolio journalPath opts

amountHasCommodity :: CommoditySymbol -> Amount -> Bool
amountHasCommodity comm amt = acommodity amt == comm

postingAmounts :: Posting -> [Amount]
postingAmounts = amountsRaw . pamount

data PendingLeg
  = PendingRestruct CommoditySymbol Quantity Quantity
  | PendingGrant CommoditySymbol Quantity Quantity Quantity Quantity
  | PendingBuy CommoditySymbol Quantity (Maybe Quantity) Quantity Quantity
  | PendingSell CommoditySymbol Quantity Quantity Quantity

legWeight :: PendingLeg -> Maybe Quantity
legWeight PendingRestruct {} = Nothing
legWeight (PendingGrant _ _ _ gross _) = Just gross
legWeight (PendingBuy _ _ _ totalVal _) = Just totalVal
legWeight (PendingSell _ _ totalVal _) = Just totalVal

isBuyLeg :: PendingLeg -> Bool
isBuyLeg PendingGrant {} = True
isBuyLeg PendingBuy {} = True
isBuyLeg _ = False

-- | Apportion a non-negative fee or tax total pro-rata across positive weights,
-- assigning any sub-8dp rounding remainder to the final leg so the sum is exact.
apportionAmount :: Quantity -> [Quantity] -> [Quantity]
apportionAmount _ [] = []
apportionAmount total weights
  | total == 0 = replicate (length weights) 0
  | otherwise =
      let totalWeight = toRational (sum weights)
          n = toInteger (length weights)
          shares =
            [ roundTo 8 $
                fromRational $
                  if totalWeight > 0
                    then toRational total * (toRational w / totalWeight)
                    else toRational total / fromInteger n
            | w <- init weights
            ]
       in shares ++ [total - sum shares]

-- 4. Transaction Processor
processTxn ::
  PriceOracle ->
  Options ->
  (Map CommoditySymbol Quantity, [CgtRow]) ->
  Transaction ->
  (Map CommoditySymbol Quantity, [CgtRow])
processTxn oracle opts (bals, rows) txn =
  let (bals', newRows) = processTxnStep oracle opts bals txn
   in (bals', rows ++ newRows)

processTxnStep ::
  PriceOracle ->
  Options ->
  Map CommoditySymbol Quantity ->
  Transaction ->
  (Map CommoditySymbol Quantity, [CgtRow])
processTxnStep oracle Options {..} balMap t =
  let -- Convert an Amount to the target currency using the oracle (or explicit @/@@ cost fallback)
      toTarget :: Amount -> Quantity
      toTarget amt = case oracle (tdate t, acommodity amt, Just targetCurrency) of
        Just (_, rate) -> aquantity amt * rate
        Nothing
          | amountHasCommodity targetCurrency amt -> aquantity amt
          | otherwise ->
              case acost amt of
                Just (TotalCost costAmt) -> abs (toTarget costAmt) * signum (aquantity amt)
                Just (UnitCost costAmt) -> abs (toTarget costAmt) * aquantity amt
                Nothing -> 0

      requested = nub [c | c <- commodities, not (T.null c)]
      isTarget sym
        | not (null requested) = sym `elem` requested
        | otherwise = not (isCurrencyCommodity targetCurrency sym)

      matchedAssetPostings :: [Posting]
      matchedAssetPostings = filter (matchesPosting accountQuery) (tpostings t)

      activeComms :: [CommoditySymbol]
      activeComms =
        nub
          [ sym
          | p <- matchedAssetPostings,
            amt <- postingAmounts p,
            let sym = acommodity amt,
            isTarget sym
          ]

      -- Identify fees & stamp duty in target currency across the transaction
      feesAcct = Acct feesAcctRegex
      feePostings :: [Posting]
      feePostings = filter (matchesAccount feesAcct . paccount) (tpostings t)
      txnTotalFees :: Quantity
      txnTotalFees = abs $ sum $ map toTarget (concatMap postingAmounts feePostings)

      stampDutyAcct = Acct stampDutyAcctRegex
      stampDutyPostings :: [Posting]
      stampDutyPostings = filter (matchesAccount stampDutyAcct . paccount) (tpostings t)
      txnTotalStampDuty :: Quantity
      txnTotalStampDuty = abs $ sum $ map toTarget (concatMap postingAmounts stampDutyPostings)

      isIncomeOrEquity = any (matchesIncomeOrEquity . paccount) (tpostings t)
      isSplit = any (matchesAccount (Acct defaultSplitsRegex) . paccount) (tpostings t)

      buildLeg ::
        Map CommoditySymbol Quantity ->
        CommoditySymbol ->
        (Map CommoditySymbol Quantity, Maybe PendingLeg)
      buildLeg bals comm =
        let commPostings =
              filter (any (amountHasCommodity comm) . postingAmounts) matchedAssetPostings
            netChange =
              sum
                [ aquantity amt
                | p <- commPostings,
                  amt <- postingAmounts p,
                  amountHasCommodity comm amt
                ]
            currentBal = Map.findWithDefault 0 comm bals
            newBal = currentBal + netChange
            valueFromCost =
              case [amt | p <- commPostings, amt <- postingAmounts p, amountHasCommodity comm amt] of
                [assetAmount] -> do
                  cost <- acost assetAmount
                  return $ case cost of
                    TotalCost costAmt -> abs $ toTarget costAmt
                    UnitCost costAmt -> abs (toTarget costAmt) * abs netChange
                _ -> Nothing
            balancingPostings =
              [ p
              | p <- tpostings t,
                p `notElem` commPostings,
                p `notElem` feePostings,
                p `notElem` stampDutyPostings
              ]
            valueFromBalancingPostings =
              abs $ sum $ map toTarget (concatMap postingAmounts balancingPostings)
            totalValue = fromMaybe valueFromBalancingPostings valueFromCost
            mLeg
              | isSplit = Just (PendingRestruct comm currentBal newBal)
              | netChange > 0 && totalValue < 0.01 && isIncomeOrEquity =
                  let mktPrice = getMarketValue oracle (tdate t) comm targetCurrency
                      grossAmount = mktPrice * netChange
                   in Just (PendingGrant comm netChange mktPrice grossAmount newBal)
              | netChange > 0 =
                  Just (PendingBuy comm netChange valueFromCost totalValue newBal)
              | netChange < 0 =
                  Just (PendingSell comm (abs netChange) totalValue newBal)
              | otherwise = Nothing
         in case mLeg of
              Nothing -> (bals, Nothing)
              Just leg -> (Map.insert comm newBal bals, Just leg)

      (finalBals, pendingLegs) =
        foldl'
          ( \(bs, acc) comm ->
              let (bs', mLeg) = buildLeg bs comm
               in (bs', maybe acc (\l -> acc ++ [l]) mLeg)
          )
          (balMap, [])
          activeComms

      tradeLegs = [(idx, l, w) | (idx, l) <- zip [0 :: Int ..] pendingLegs, Just w <- [legWeight l]]
      feeMap =
        Map.fromList $
          zip
            [idx | (idx, _, _) <- tradeLegs]
            (apportionAmount txnTotalFees [w | (_, _, w) <- tradeLegs])

      buyLegs = [(idx, w) | (idx, l, w) <- tradeLegs, isBuyLeg l]
      taxTargets
        | not (null buyLegs) = buyLegs
        | otherwise = [(idx, w) | (idx, _, w) <- tradeLegs]
      taxMap =
        Map.fromList $
          zip
            [idx | (idx, _) <- taxTargets]
            (apportionAmount txnTotalStampDuty [w | (_, w) <- taxTargets])

      finalizeLeg :: Int -> PendingLeg -> CgtRow
      finalizeLeg idx leg =
        let legFees = Map.findWithDefault 0 idx feeMap
            legTax = Map.findWithDefault 0 idx taxMap
         in case leg of
              PendingRestruct comm oldBal newBal ->
                RestructuringRow (tdate t) comm oldBal newBal
              PendingGrant comm qty mktPrice grossAmount newBal ->
                TradeRow
                  (tdate t)
                  Buy
                  comm
                  qty
                  mktPrice
                  grossAmount
                  legFees
                  legTax
                  newBal
                  "Spin-off/Grant (Mkt Val Est)"
              PendingBuy comm qty mCost totalVal newBal ->
                let grossAmount = case mCost of
                      Just _ -> totalVal -- Value from @/@@ is pre-fees
                      Nothing -> totalVal - legFees - legTax
                    price = if qty /= 0 then grossAmount / qty else 0
                 in TradeRow
                      (tdate t)
                      Buy
                      comm
                      qty
                      price
                      grossAmount
                      legFees
                      legTax
                      newBal
                      (tdescription t)
              PendingSell comm qty grossAmount newBal ->
                let price = if qty /= 0 then grossAmount / qty else 0
                 in TradeRow
                      (tdate t)
                      Sell
                      comm
                      qty
                      price
                      grossAmount
                      legFees
                      legTax
                      newBal
                      (tdescription t)
   in (finalBals, zipWith finalizeLeg [0 ..] pendingLegs)

-- Get Price from Oracle, or 0
-- N.B. PriceOracle = (Day, CommoditySymbol, Maybe CommoditySymbol) -> Maybe (CommoditySymbol, Quantity)
getMarketValue :: PriceOracle -> Day -> CommoditySymbol -> CommoditySymbol -> Quantity
getMarketValue oracle date comm target =
  maybe 0 snd $ oracle (date, comm, Just target)
