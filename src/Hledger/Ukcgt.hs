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
    rowToLineWithCurrency,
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
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T (all, any, drop, dropWhileEnd, isPrefixOf, length, null, pack, strip, toLower, toUpper, unpack)
import qualified Data.Text.IO as TIO (hPutStrLn, putStrLn)
import Data.Time (Day, addDays, fromGregorian)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Version (showVersion)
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
    ptags,
    tdate,
    tdescription,
    tpostings,
    ttags,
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
import Hledger.Ukcgt.Calc (approximateSpinOffs, formatCalcError, renderPortfolioTextReport)
import Hledger.Ukcgt.Printf ()
import Hledger.Ukcgt.Types (CgtRow (..), TradeType (..), cgtRowCommodity, restructuringFactor)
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
    infoOption,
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
import Paths_hledger_ukcgt (version)
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (stderr)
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

defaultIncomeOrEquityRegex :: Regexp
defaultIncomeOrEquityRegex = toRegexCI' "^(income|equity)(:|$)"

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

targetCurrencyIsoCode :: Text -> Text
targetCurrencyIsoCode curr =
  let stripped = T.strip curr
      upper = T.toUpper stripped
      fromHledgerSymbol =
        listToMaybe
          [ T.toUpper code
          | (_, code, sym) <- HC.currencies,
            not (T.null code),
            sym == stripped
          ]
   in case stripped of
        "" -> "GBP"
        "£" -> "GBP"
        "$" -> "USD"
        "€" -> "EUR"
        "¥" -> "JPY"
        _
          | T.length upper == 3 && T.all isAsciiUpper upper -> upper
          | Just iso <- fromHledgerSymbol -> iso
          | otherwise -> upper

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
              <> metavar "FILE"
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
          <> metavar "STAMP_DUTY_REGEX"
      )
    <*> option
      outputFormatReader
      ( long "output"
          <> short 'o'
          <> help "Output format: text, cgtcalculator.com, cgt-calc, cgtcalc, debug (default: text)"
          <> value OutputText
          <> metavar "FORMAT"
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

-- | Format a quantity with at least @minDp@ decimal places and up to 8 decimal places
-- (trimming trailing zeros past @minDp@ when finer fractional precision is present).
formatTrimmedQty :: Int -> Quantity -> String
formatTrimmedQty minDp q
  | roundTo (fromIntegral minDp) q == q = printf ("%." ++ show minDp ++ "f") q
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
    step row@SpinOffRow {..} (factors, acc) =
      let cumFactor = Map.findWithDefault 1 srCommodity factors
       in if cumFactor == 1
            then (factors, row : acc)
            else
              let qtyRat = toRational srQty * cumFactor
                  balRat = toRational srBalance * cumFactor
                  priceRat = toRational srChildPrice / cumFactor
                  rebasedRow =
                    row
                      { srQty = roundTo 8 (fromRational qtyRat),
                        srBalance = roundTo 8 (fromRational balRat),
                        srChildPrice = roundTo 8 (fromRational priceRat)
                      }
               in (factors, rebasedRow : acc)

rowToLineWithCurrency :: Text -> OutputFormat -> CgtRow -> [Text]
rowToLineWithCurrency _ OutputText _ = [] -- OutputText is rendered across all rows via renderTextReport
rowToLineWithCurrency _ OutputWebCgtCalculator (TradeRow {..}) =
  [ T.pack $
      printf
        (intercalate "\t" ["%s", "%s", "%s", "%s", "%.8f", "%.4f", "%.4f"])
        (formatTradeType OutputWebCgtCalculator trType)
        (formatTime defaultTimeLocale "%d/%m/%Y" trDate)
        (T.unpack trCommodity)
        (formatTrimmedQty 4 trQty)
        trPrice
        trExpenses
        trTax
  ]
rowToLineWithCurrency _ OutputWebCgtCalculator RestructuringRow {} = [] -- Pre-rebased via rebaseSplits
rowToLineWithCurrency _ OutputWebCgtCalculator SpinOffRow {} = [] -- Pre-converted via approximateSpinOffs
rowToLineWithCurrency targetCurr OutputKapjiCgtCalc (TradeRow {..}) =
  let isoCurr = T.unpack (targetCurrencyIsoCode targetCurr)
      -- Pre-round quantity (up to 8 dp), price (8 dp), and fees (4 dp) to match the exact
      -- decimal precisions formatted on the BUY/SELL line below. cgt-calc computes the cash
      -- balance change from those formatted CSV fields and errors if a BUY leaves a negative
      -- broker balance (even by sub-penny amounts like -8.0E-10). %f via PrintfArg Quantity
      -- prints the exact Decimal product without binary floating-point loss.
      roundedQty = roundTo 8 trQty
      roundedPrice = roundTo 8 trPrice
      roundedFees = roundTo 4 (trExpenses + trTax)
      cashAmount = case trType of
        Buy -> (roundedQty * roundedPrice) + roundedFees
        Sell -> -((roundedQty * roundedPrice) - roundedFees)
      cashRow =
        T.pack $
          printf
            "%s,TRANSFER,,1,%f,0.00,%s"
            (formatTime defaultTimeLocale "%Y-%m-%d" trDate)
            cashAmount
            isoCurr
      tradeRow =
        T.pack $
          printf
            "%s,%s,%s,%s,%.8f,%.4f,%s"
            (formatTime defaultTimeLocale "%Y-%m-%d" trDate)
            (formatTradeType OutputKapjiCgtCalc trType)
            (T.unpack trCommodity)
            (formatTrimmedQty 3 trQty)
            trPrice
            (trExpenses + trTax)
            isoCurr
   in case trType of
        Buy -> [cashRow, tradeRow]
        Sell -> [tradeRow, cashRow]
rowToLineWithCurrency targetCurr OutputKapjiCgtCalc (RestructuringRow {..}) =
  [ T.pack $
      printf
        "%s,STOCK_SPLIT,%s,%.6f,0.00,0.00,%s"
        (formatTime defaultTimeLocale "%Y-%m-%d" rrDate)
        (T.unpack rrCommodity)
        (rrNewQty - rrOldQty)
        (T.unpack (targetCurrencyIsoCode targetCurr))
  ]
rowToLineWithCurrency targetCurr OutputKapjiCgtCalc (SpinOffRow {..}) =
  let isoCurr = T.unpack (targetCurrencyIsoCode targetCurr)
      dateStr = formatTime defaultTimeLocale "%Y-%m-%d" srDate
      roundedFees = roundTo 4 srExpenses
      spinLine =
        T.pack $
          printf
            "%s,SPIN_OFF,%s,%s,,%.4f,%s"
            dateStr
            (T.unpack srCommodity)
            (formatTrimmedQty 4 srQty)
            srExpenses
            isoCurr
   in if roundedFees > 0
        then
          [ T.pack $ printf "%s,TRANSFER,,1,%f,0.00,%s" dateStr roundedFees isoCurr,
            spinLine
          ]
        else [spinLine]
rowToLineWithCurrency _ OutputGallowayCgtCalc (TradeRow {..}) =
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
rowToLineWithCurrency _ OutputGallowayCgtCalc rr@(RestructuringRow {..}) =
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
rowToLineWithCurrency _ OutputGallowayCgtCalc SpinOffRow {} = [] -- Pre-converted via approximateSpinOffs
rowToLineWithCurrency _ OutputDebug row = [T.pack $ show row]

-- Format the CgtRow into the required string format(s)
rowToLine :: OutputFormat -> CgtRow -> [Text]
rowToLine = rowToLineWithCurrency "£"

versionOpt :: Parser (a -> a)
versionOpt =
  infoOption
    ("hledger-ukcgt " ++ showVersion version)
    (long "version" <> short 'V' <> help "Show version information")

-- 3. Main Execution
main :: IO ()
main = execParser (info (opts <**> versionOpt <**> helper) fullDesc) >>= runApp TIO.putStrLn

runApp :: (Text -> IO ()) -> Options -> IO ()
runApp outputFn opts@Options {..} = do
  -- Determine journal file
  journalPath <- case journalFile of
    Just path -> return path
    Nothing -> do
      mledgerFile <- lookupEnv "LEDGER_FILE"
      case mledgerFile of
        Just path | not (null path) -> return path
        _ -> do
          home <- getHomeDirectory
          let defaultPath = home </> ".hledger.journal"
          exists <- doesFileExist defaultPath
          if exists
            then return defaultPath
            else die "Could not find a journal file. Please specify one with -f, set LEDGER_FILE, or create ~/.hledger.journal."

  -- Load Journal & Extract Portfolio
  (resolvedComms, chronologicalRows) <- readJournalPortfolio journalPath opts >>= either die return
  let resolvedSet = Set.fromList resolvedComms
      keepResolved r = null resolvedComms || Set.member (cgtRowCommodity r) resolvedSet
      formatRow = rowToLineWithCurrency targetCurrency outputFormat
  -- Output
  outputRows <- case outputFormat of
    OutputText ->
      either die return (renderPortfolioTextReport resolvedComms targetCurrency chronologicalRows)
    OutputWebCgtCalculator -> do
      (warns, approxRows) <- either (die . formatCalcError) return (approximateSpinOffs chronologicalRows)
      mapM_ (TIO.hPutStrLn stderr) warns
      let visibleRows = filter keepResolved (rebaseSplits approxRows)
      return $ concatMap formatRow visibleRows
    OutputGallowayCgtCalc -> do
      (warns, approxRows) <- either (die . formatCalcError) return (approximateSpinOffs chronologicalRows)
      mapM_ (TIO.hPutStrLn stderr) warns
      let visibleRows = filter keepResolved approxRows
      return $ concatMap formatRow visibleRows
    OutputKapjiCgtCalc ->
      return $
        "Date,Action,Symbol,Quantity,Price,Fees,Currency"
          : concatMap formatRow chronologicalRows
    OutputDebug ->
      return $ concatMap formatRow (filter keepResolved chronologicalRows)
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

findSpinOffTag :: [(Text, Text)] -> Maybe CommoditySymbol
findSpinOffTag tags =
  listToMaybe
    [ trimmed
    | (k, v) <- tags,
      T.toLower k `elem` ["spinoff", "spinoff-from", "spin-off"],
      let trimmed = T.strip v,
      not (T.null trimmed)
    ]

extractSplitsSubaccount :: Text -> Maybe CommoditySymbol
extractSplitsSubaccount acct =
  let prefix = "equity:splits:"
   in if prefix `T.isPrefixOf` T.toLower acct
        then
          let suffix = T.strip (T.drop (T.length prefix) acct)
           in if T.null suffix then Nothing else Just suffix
        else Nothing

detectSpinOffParent :: Bool -> Transaction -> [Posting] -> CommoditySymbol -> Maybe CommoditySymbol
detectSpinOffParent isSplit txn commPostings comm =
  case findSpinOffTag (concatMap ptags commPostings) of
    Just parent -> Just parent
    Nothing ->
      case findSpinOffTag (ttags txn) of
        Just parent -> Just parent
        Nothing
          | isSplit ->
              listToMaybe
                [ sub
                | p <- tpostings txn,
                  Just sub <- [extractSplitsSubaccount (paccount p)],
                  sub /= comm
                ]
          | otherwise -> Nothing

-- | Expand a set of target commodities with any connected spin-off parents/siblings
-- so single-commodity queries (e.g. @-c GEV@) still have the parent S104 pool history.
expandSpinOffFamilies :: Options -> Journal -> [CommoditySymbol] -> [CommoditySymbol]
expandSpinOffFamilies Options {..} journal startComms
  | null startComms = []
  | Map.null adjMap = startComms
  | otherwise =
      let reachable = bfs Set.empty startComms
       in nub (startComms ++ Set.toAscList reachable)
  where
    edges =
      [ (sym, parent)
      | txn <- jtxns journal,
        let isSplit = any (matchesAccount (Acct defaultSplitsRegex) . paccount) (tpostings txn),
        let matched = filter (matchesPosting accountQuery) (tpostings txn),
        let syms = nub [acommodity amt | p <- matched, amt <- postingAmounts p, not (isCurrencyCommodity targetCurrency (acommodity amt))],
        sym <- syms,
        let commPs = filter (any (amountHasCommodity sym) . postingAmounts) matched,
        Just parent <- [detectSpinOffParent isSplit txn commPs sym]
      ]
    adjMap :: Map CommoditySymbol (Set CommoditySymbol)
    adjMap =
      foldl'
        ( \m (a, b) ->
            Map.insertWith Set.union a (Set.singleton b) $
              Map.insertWith Set.union b (Set.singleton a) m
        )
        Map.empty
        edges
    bfs visited [] = visited
    bfs visited (x : xs)
      | Set.member x visited = bfs visited xs
      | otherwise =
          let neighbors = Set.toList (Map.findWithDefault Set.empty x adjMap)
           in bfs (Set.insert x visited) (neighbors ++ xs)

-- | Extract resolved target commodities and chronological 'CgtRow's from a parsed 'Journal'.
extractJournalPortfolio :: Options -> Journal -> ([CommoditySymbol], [CgtRow])
extractJournalPortfolio opts rawJournal =
  let journal = journalPostingsAddAccountTags rawJournal
      resolvedComms = resolveCommodities opts journal
      extractionComms = expandSpinOffFamilies opts journal resolvedComms
      optsExtraction = opts {commodities = extractionComms}
      oracle = journalPriceOracle False journal
      relevantTxns = sortBy (\a b -> compare (tdate a) (tdate b)) $ jtxns journal
      step (bals, revAcc) txn =
        let (bals', newRows) = processTxnStep oracle optsExtraction bals txn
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
  | PendingSpinOff CommoditySymbol CommoditySymbol Quantity Quantity Quantity Quantity
  | PendingGrant CommoditySymbol Quantity Quantity Quantity Quantity
  | PendingBuy CommoditySymbol Quantity (Maybe Quantity) Quantity Quantity
  | PendingSell CommoditySymbol Quantity Quantity Quantity

legWeight :: PendingLeg -> Maybe Quantity
legWeight PendingRestruct {} = Nothing
legWeight (PendingSpinOff _ _ qty childPrice _ _) = Just (qty * childPrice)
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

-- | Look up post-spin-off market prices (in 'targetCurr') for a parent security and its
-- spun-off child securities, searching up to 7 days from 'spinDate' for the first day
-- on which quotations exist for all involved securities (TCGA 1992 s.130(1)(a)).
resolveSpinOffPrices ::
  PriceOracle ->
  Day ->
  CommoditySymbol ->
  CommoditySymbol ->
  [CommoditySymbol] ->
  (Quantity, Map CommoditySymbol Quantity)
resolveSpinOffPrices oracle spinDate targetCurr parentComm childComms =
  let lookupPos d sym
        | sym == targetCurr = Just 1
        | otherwise =
            case oracle (d, sym, Just targetCurr) of
              Just (_, r) | r > 0 -> Just r
              _ -> Nothing
      candidateDays = [addDays off spinDate | off <- [0 .. 7]]
      tryDay d = do
        pPrice <- lookupPos d parentComm
        cPrices <- traverse (lookupPos d) childComms
        Just (pPrice, Map.fromList (zip childComms cPrices))
   in case [res | d <- candidateDays, Just res <- [tryDay d]] of
        res : _ -> res
        [] ->
          ( fromMaybe 0 (lookupPos spinDate parentComm),
            Map.fromList [(c, fromMaybe 0 (lookupPos spinDate c)) | c <- childComms]
          )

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

      isIncomeOrEquity = any (matchesAccount (Acct defaultIncomeOrEquityRegex) . paccount) (tpostings t)
      isSplit = any (matchesAccount (Acct defaultSplitsRegex) . paccount) (tpostings t)

      -- Pre-resolve market prices for any spin-off groups in this transaction
      spinOffPairs :: [(CommoditySymbol, CommoditySymbol)]
      spinOffPairs =
        [ (comm, parent)
        | comm <- activeComms,
          let commPs = filter (any (amountHasCommodity comm) . postingAmounts) matchedAssetPostings,
          Just parent <- [detectSpinOffParent isSplit t commPs comm]
        ]
      spinOffParents = nub (map snd spinOffPairs)
      spinOffPricesByParent :: Map CommoditySymbol (Quantity, Map CommoditySymbol Quantity)
      spinOffPricesByParent =
        Map.fromList
          [ ( parent,
              resolveSpinOffPrices
                oracle
                (tdate t)
                targetCurrency
                parent
                [c | (c, p) <- spinOffPairs, p == parent]
            )
          | parent <- spinOffParents
          ]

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
            mSpinParent = detectSpinOffParent isSplit t commPostings comm
            commAmounts =
              [ amt
              | p <- commPostings,
                amt <- postingAmounts p,
                amountHasCommodity comm amt
              ]
            signedAmountCost amt = do
              cost <- acost amt
              return $ case cost of
                TotalCost costAmt -> abs (toTarget costAmt) * signum (aquantity amt)
                UnitCost costAmt -> abs (toTarget costAmt) * aquantity amt
            valueFromCost
              | null commAmounts = Nothing
              | otherwise = abs . sum <$> traverse signedAmountCost commAmounts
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
            mLeg =
              case mSpinParent of
                Just parentComm ->
                  let (pPrice, cMap) =
                        Map.findWithDefault (0, Map.empty) parentComm spinOffPricesByParent
                      cPrice = Map.findWithDefault 0 comm cMap
                   in Just (PendingSpinOff comm parentComm netChange cPrice pPrice newBal)
                Nothing
                  | isSplit -> Just (PendingRestruct comm currentBal newBal)
                  | netChange > 0 && totalValue < 0.01 && isIncomeOrEquity ->
                      let mktPrice = getMarketValue oracle (tdate t) comm targetCurrency
                          grossAmount = mktPrice * netChange
                       in Just (PendingGrant comm netChange mktPrice grossAmount newBal)
                  | netChange > 0 ->
                      Just (PendingBuy comm netChange valueFromCost totalValue newBal)
                  | netChange < 0 ->
                      Just (PendingSell comm (abs netChange) totalValue newBal)
                  | otherwise -> Nothing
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
              PendingSpinOff comm parentComm qty childPrice parentPrice newBal ->
                SpinOffRow
                  { srDate = tdate t,
                    srCommodity = comm,
                    srParentCommodity = parentComm,
                    srQty = qty,
                    srBalance = newBal,
                    srChildPrice = childPrice,
                    srParentPrice = parentPrice,
                    srExpenses = legFees + legTax,
                    srNotes = tdescription t
                  }
              PendingGrant comm qty mktPrice grossAmount newBal ->
                let grantNote
                      | T.null (tdescription t) = "Grant/Vest (market value)"
                      | otherwise = tdescription t
                 in TradeRow
                      (tdate t)
                      Buy
                      comm
                      qty
                      mktPrice
                      grossAmount
                      legFees
                      legTax
                      newBal
                      grantNote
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
