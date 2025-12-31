{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hledger.Ukcgt
  ( main,
    runApp,
    processTxn,
    CgtRow (..),
    Options (..),
    rowToLine,
  )
where

import Control.Monad.Trans.Except (runExceptT)
import Data.List (sortBy)
import Data.Text (Text)
import qualified Data.Text as T (isInfixOf, pack, toUpper, unpack)
import qualified Data.Text.IO as TIO (putStrLn)
import Data.Time (Day)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Hledger.Data.Amount (amountsRaw)
import Hledger.Data.Types
  ( Amount,
    MarketPrice,
    MixedAmount,
    Posting,
    Quantity,
    Transaction,
    acommodity,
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
import Hledger.Utils.Regex (Regexp, toRegexCI)
import Options.Applicative
  ( Parser,
    ReadM,
    eitherReader,
    execParser,
    fullDesc,
    help,
    helper,
    info,
    long,
    metavar,
    option,
    optional,
    short,
    showDefault,
    strOption,
    value,
    (<**>),
  )
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import Text.Printf (printf)

-- Custom ReadM for Regexp from String
regexpReader :: ReadM Regexp
regexpReader = eitherReader $ toRegexCI . T.pack

-- Default fees regex
defaultFeesRegex :: Regexp
defaultFeesRegex = case toRegexCI "^expenses" of
  Left err -> error $ "Invalid default fees regex: " ++ err
  Right r -> r

-- 1. Configuration & CLI
data Options = Options
  { journalFile :: Maybe String,
    commodity :: Text,
    accountRegex :: Regexp,
    feesAcctRegex :: Regexp
  }

opts :: Parser Options
opts =
  Options
    <$> optional (strOption (long "file" <> short 'f' <> help "Path to hledger journal (optional, defaults to LEDGER_FILE or ~/.hledger.journal)"))
    <*> (T.pack <$> strOption (long "commodity" <> short 'c' <> help "Commodity symbol (e.g. GOOG)"))
    <*> option regexpReader (long "account" <> short 'a' <> help "Account regex (e.g. assets:broker)" <> metavar "ACCOUNT_REGEX")
    <*> option regexpReader (long "fees" <> help "Regex for fees accounts" <> value defaultFeesRegex <> showDefault <> metavar "FEES_REGEX")

-- 2. Data Structure for Calculator
-- https://cgtcalculator.com/instructions.htm
data CgtRow
  = TradeRow
      { trDate :: Day,
        trType :: Text,
        trCommodity :: Text,
        trQty :: Double,
        trPrice :: Double,
        trExpenses :: Double,
        trNotes :: Text
      }
  | RestructuringRow
      { rrDate :: Day,
        rrCommodity :: Text,
        rrOldQty :: Double,
        rrNewQty :: Double
      }

-- Format the CgtRow into the required string format
rowToLine :: CgtRow -> Text
rowToLine (TradeRow {..}) =
  T.pack $
    printf
      "%s,%s,%s,%.4f,%.4f,%.4f,%.4f"
      (T.unpack $ T.toUpper trType)
      (formatTime defaultTimeLocale "%d/%m/%Y" trDate)
      (T.unpack trCommodity)
      trQty
      trPrice
      trExpenses
      (0.0 :: Double) -- Tax, hardcoded to 0.0 for now
rowToLine (RestructuringRow {..}) =
  let factor = if rrOldQty > 0 then rrNewQty / rrOldQty else 0
   in T.pack $
        printf
          "R,%s,%s,%.6f"
          (formatTime defaultTimeLocale "%d/%m/%Y" rrDate)
          (T.unpack rrCommodity)
          factor

-- 3. Main Execution
main :: IO ()
main = execParser (info (opts <**> helper) fullDesc) >>= runApp TIO.putStrLn

runApp :: (Text -> IO ()) -> Options -> IO ()
runApp outputFn Options {..} = do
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
  -- Filter & Sort Transactions
  let commText = commodity
      -- We now process all historical transactions in order
      relevantTxns :: [Transaction]
      relevantTxns = sortBy (\a b -> compare (tdate a) (tdate b)) $ jtxns journal
  -- Process with running balance
  let (_, rows) = foldl (processTxn oracle commText accountRegex feesAcctRegex) (0, []) relevantTxns
  -- Output
  outputFn "Type,Date,Company,Shares,Price,Charges,Tax"
  mapM_ (outputFn . rowToLine) (reverse rows)

-- 4. Transaction Processor
processTxn :: PriceOracle -> Text -> Regexp -> Regexp -> (Double, [CgtRow]) -> Transaction -> (Double, [CgtRow])
processTxn oracle targetComm targetAcctRegex feesAcctRegex (currentBal, rows) t =
  let targetAcct = Acct targetAcctRegex
      -- A. Identify the Asset Posting (The Share Change)
      assetPostings :: [Posting]
      assetPostings =
        filter
          ( \p ->
              matchesAccount targetAcct (paccount p)
                && any ((== targetComm) . acommodity) (amountsRaw $ pamount p)
          )
          (tpostings t)
      qToDouble :: Quantity -> Double
      qToDouble = fromRational . toRational
      netChange :: Quantity
      netChange = sum $ map (sum . map aquantity . filter ((== targetComm) . acommodity) . amountsRaw . pamount) assetPostings
      netChangeD :: Double
      netChangeD = qToDouble netChange
      newBal = currentBal + netChangeD
      -- B. Identify the "Funding" Posting (Cash or Equity)
      isCashAccount p = any (`T.isInfixOf` paccount p) ["cash", "bank", "liabilities"]
      cashPostings = [p | p <- filter isCashAccount (tpostings t), p `notElem` assetPostings]
      -- Calculate "Real" Cost (Cash movement)
      totalCashValue :: Quantity
      totalCashValue = sum $ map (sum . map aquantity . amountsRaw . pamount) cashPostings
      realCost = abs $ qToDouble totalCashValue
      -- Identify fees
      feePostings = filter (matchesAccount (Acct feesAcctRegex) . paccount) (tpostings t)
      totalFees :: Quantity
      totalFees = sum $ map (sum . map aquantity . amountsRaw . pamount) feePostings
      totalFeesD = abs $ qToDouble totalFees
      -- Heuristics for Event Type
      isEquity = any (\p -> "equity" `T.isInfixOf` paccount p) (tpostings t)
      isSplit =
        case toRegexCI "equity:splits" of
          Left _ -> False
          Right r -> any (matchesAccount (Acct r) . paccount) (tpostings t)
      -- C. Market Price Lookup (Fallback if no Cash Cost)
      mktPrice = getMarketValue oracle (tdate t) targetComm
      estValue = abs netChangeD * mktPrice
      -- D. Create the new row based on transaction type
      maybeNewRow
        -- 1. Split / Consolidation (Quantity changes, no value change)
        | isSplit = Just $ RestructuringRow (tdate t) targetComm currentBal newBal
        -- 2. Spin-off / Grant (Positive Change, No Cash Cost)
        | netChangeD > 0 && realCost < 0.01 && isEquity =
            Just $ TradeRow (tdate t) "Buy" targetComm netChangeD mktPrice totalFeesD "Spin-off/Grant (Mkt Val Est)"
        -- 3. Standard Buy (Positive Change, Paid Cash)
        | netChangeD > 0 =
            let price = if netChangeD /= 0 then realCost / netChangeD else 0
             in Just $ TradeRow (tdate t) "Buy" targetComm netChangeD price totalFeesD (tdescription t)
        -- 4. Standard Sell (Negative Change)
        | netChangeD < 0 =
            let proceeds = if realCost > 0 then realCost else estValue
                price = if netChangeD /= 0 then proceeds / abs netChangeD else 0
             in Just $ TradeRow (tdate t) "Sell" targetComm (abs netChangeD) price totalFeesD (tdescription t)
        -- 5. Fallback (ignore)
        | otherwise = Nothing
   in if null assetPostings
        then (currentBal, rows)
        else case maybeNewRow of
          Just newRow -> (newBal, newRow : rows)
          Nothing -> (currentBal, rows)

-- Helper: Get Price from Oracle
getMarketValue :: PriceOracle -> Day -> Text -> Double
getMarketValue oracle date comm =
  case oracle (date, comm, Nothing) of
    Nothing -> 0.0
    Just (_, rate) -> fromRational . toRational $ rate
