{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hledger.Ukcgt
  ( main,
    runApp,
    processTxn,
    CsvRow (..),
    Options (..),
  )
where

import Control.Monad.Trans.Except (runExceptT)
import Data.List (sortBy)
import Data.Text (Text)
import qualified Data.Text as T (pack, isInfixOf)
import qualified Data.Text.IO as TIO (putStrLn)
import Data.Time (Day)
import Hledger.Data.Amount (amountsRaw)
import Hledger.Data.Types
  ( Amount,
    MarketPrice,
    MixedAmount,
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
    execParser,
    fullDesc,
    help,
    helper,
    info,
    long,
    optional,
    short,
    strOption,
    value,
    showDefault,
    (<**>),
    ReadM,
    eitherReader,
    option,
    metavar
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
opts = Options
  <$> optional (strOption (long "file" <> short 'f' <> help "Path to hledger journal (optional, defaults to LEDGER_FILE or ~/.hledger.journal)"))
  <*> (T.pack <$> strOption (long "commodity" <> short 'c' <> help "Commodity symbol (e.g. GOOG)"))
  <*> option regexpReader (long "account" <> short 'a' <> help "Account regex (e.g. assets:broker)" <> metavar "ACCOUNT_REGEX")
  <*> option regexpReader (long "fees" <> help "Regex for fees accounts" <> value defaultFeesRegex <> showDefault <> metavar "FEES_REGEX")

-- 2. Data Structure for Calculator
-- https://cgtcalculator.com/instructions.htm
data CsvRow = CsvRow
  { rDate :: Day,
    rType :: Text,
    rQty1 :: Double, -- Primary Amount / Old Qty
    rPrice :: Double, -- Unit Price
    rQty2 :: Double, -- Secondary Amount / New Qty
    rCost :: Double, -- Total Value/Cost (Absolute)
    rExpenses :: Double, -- Fees/Charges
    rNotes :: Text
  }

-- https://cgtcalculator.com/instructions.htm
-- B/S, Date dd/mm/yyyy, Company, # Shares, £ Price, £ Charges, £ Tax
rowToLine :: CsvRow -> Text
rowToLine CsvRow {..} =
  T.pack $
    printf
      "%s,%s,%.4f,%.4f,%.4f,,%.4f,%s"
      (show rDate)
      rType
      rQty1
      rPrice
      (if rType `elem` ["Split", "Consolidation"] then rQty2 else 0)
      rExpenses
      rNotes

-- 3. Main Execution
main :: IO ()
main = do
  opts_parsed <- execParser (info (opts <**> helper) fullDesc)
  runApp opts_parsed

runApp :: Options -> IO ()
runApp Options {..} = do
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
  j <- either (die . show) return jRes
  -- Build Price Oracle (Process P directives)
  let oracle = journalPriceOracle True j
  -- Filter & Sort Transactions
  let commText = commodity
      -- We now process all historical transactions in order
      relevantTxns = sortBy (\a b -> compare (tdate a) (tdate b)) $ jtxns j
  -- Process with running balance
  let (_, rows) = foldl (processTxn oracle commText accountRegex feesAcctRegex) (0, []) relevantTxns
  -- Output (reversing list to keep it chronological, as foldl reverses order)
  TIO.putStrLn "Date,Type,Amount,Price,Amount2,Price2,Expenses,Notes"
  mapM_ (TIO.putStrLn . rowToLine) (reverse rows)

-- 4. Transaction Processor
processTxn :: PriceOracle -> Text -> Regexp -> Regexp -> (Double, [CsvRow]) -> Transaction -> (Double, [CsvRow])
processTxn oracle targetComm targetAcctRegex feesAcctRegex (currentBal, rows) t =
  let targetAcct = Acct targetAcctRegex
      -- A. Identify the Asset Posting (The Share Change)
      assetPostings =
        filter
          ( \p ->
              (matchesAccount targetAcct (paccount p))
                && (any ((== targetComm) . acommodity) (amountsRaw $ pamount p))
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
      -- D. Determine Row Logic
      (rType, qty1, qty2, finalCost, finalPrice, note)
        -- 1. Split / Consolidation (Quantity changes, no value change)
        -- Qty1 is Old Qty (currentBal), Qty2 is New Qty (newBal)
        | isSplit && netChangeD > 0 = ("Split", currentBal, newBal, 0, 0, "Stock Split")
        | isSplit && netChangeD < 0 = ("Consolidation", currentBal, newBal, 0, 0, "Consolidation")
        -- 2. Spin-off / Grant (Positive Change, No Cash Cost)
        | netChangeD > 0 && realCost < 0.01 && isEquity =
            ("Buy", netChangeD, 0, estValue, mktPrice, "Spin-off/Grant (Mkt Val Est)")
        -- 3. Standard Buy (Positive Change, Paid Cash)
        | netChangeD > 0 =
            let cost = if realCost > 0 then realCost else estValue
                price = if netChangeD /= 0 then cost / netChangeD else 0
             in ("Buy", netChangeD, 0, cost, price, tdescription t)
        -- 4. Standard Sell (Negative Change)
        | netChangeD < 0 =
            let proceeds = if realCost > 0 then realCost else estValue
                price = if netChangeD /= 0 then proceeds / abs netChangeD else 0
             in ("Sell", abs netChangeD, 0, proceeds, price, tdescription t)
        -- 5. Fallback
        | otherwise = ("Transfer", netChangeD, 0, 0, 0, "Transfer")
      newRow = CsvRow (tdate t) rType qty1 finalPrice qty2 finalCost totalFeesD note
   in if null assetPostings
        then (currentBal, rows)
        else (newBal, newRow : rows)

-- Helper: Get Price from Oracle
getMarketValue :: PriceOracle -> Day -> Text -> Double
getMarketValue oracle date comm =
  case oracle (date, comm, Nothing) of
    Nothing -> 0.0
    Just (_, rate) -> fromRational . toRational $ rate
