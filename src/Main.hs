{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main where

import Data.List (sortBy)
import Data.Time (Day)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Options.Applicative
import Hledger.Read (readJournalFile)
import Hledger.Read.InputOptions (definputopts)
import Hledger.Query (matchesAccount)
import Hledger.Data (PriceOracle, MarketPrice, Transaction)
import Hledger.Data.Valuation (journalPriceOracle)
import System.Exit (die)
import Text.Printf (printf)

-- 1. Configuration & CLI
data Options = Options
  { journalFile :: String
  , commodity   :: String
  , account     :: String
  }

opts :: Parser Options
opts = Options
  <$> strOption (long "file" <> short 'f' <> help "Path to hledger journal")
  <*> strOption (long "commodity" <> short 'c' <> help "Commodity symbol (e.g. GOOG)")
  <*> strOption (long "account" <> short 'a' <> help "Account regex (e.g. assets:broker)")

-- 2. Data Structure for Calculator
data CsvRow = CsvRow
  { rDate   :: Day
  , rType   :: Text
  , rQty1   :: Double    -- Primary Amount / Old Qty
  , rPrice  :: Double    -- Unit Price
  , rQty2   :: Double    -- Secondary Amount / New Qty
  , rCost   :: Double    -- Total Value/Cost (Absolute)
  , rNotes  :: Text
  }

rowToLine :: CsvRow -> Text
rowToLine CsvRow{..} = T.pack $ printf "%s,%s,%.4f,%.4f,%.4f,,0,%s"
  (show rDate)
  rType
  rQty1
  rPrice
  (if rType `elem` ["Split", "Consolidation"] then rQty2 else 0)
  rNotes

-- 3. Main Execution
main :: IO ()
main = do
  Options{..} <- execParser (info (opts <**> helper) fullDesc)
  
  -- Load Journal
  jRes <- readJournalFile definputopts journalFile
  j <- either (die . show) return jRes

  -- Build Price Oracle (Process P directives)
  let oracle = journalPriceOracle True j 

  -- Filter & Sort Transactions
  let commText = T.pack commodity
      -- We now process all historical transactions in order
      relevantTxns = sortBy (\a b -> compare (tdate a) (tdate b)) $ jtxns j

  -- Process with running balance
  let (_, rows) = foldl (processTxn oracle commText (T.pack account)) (0, []) relevantTxns

  -- Output (reversing list to keep it chronological, as foldl reverses order)
  TIO.putStrLn "Date,Type,Amount,Price,Amount2,Price2,Expenses,Notes"
  mapM_ (TIO.putStrLn . rowToLine) (reverse rows)

-- 4. Transaction Processor
processTxn :: PriceOracle -> Text -> Text -> (Double, [CsvRow]) -> Transaction -> (Double, [CsvRow])
processTxn oracle targetComm targetAcct (currentBal, rows) t =
  let
    -- A. Identify the Asset Posting (The Share Change)
    assetPostings = filter (\p -> (paccount p `matchesAccount` targetAcct) 
                               && (acommodity (pamount p) == targetComm)) 
                           (tpostings t)
    
    netChange = sum $ map (quantity . pamount) assetPostings
    newBal    = currentBal + netChange
    
    -- B. Identify the "Funding" Posting (Cash or Equity)
    isCashAccount p = any (`T.isInfixOf` paccount p) ["cash", "bank", "liabilities"]
    cashPostings    = filter isCashAccount (tpostings t)
    
    -- Calculate "Real" Cost (Cash movement)
    totalCashValue = sum $ map (quantity . pamount) cashPostings
    realCost       = abs totalCashValue

    -- Heuristics for Event Type
    isEquity  = any (\p -> "equity" `T.isInfixOf` paccount p) (tpostings t)
    isSplit   = any (\p -> "equity:splits" `matchesAccount` paccount p) (tpostings t)
    
    -- C. Market Price Lookup (Fallback if no Cash Cost)
    mktPrice  = getMarketValue oracle (tdate t) targetComm
    estValue  = (abs netChange) * mktPrice

    -- D. Determine Row Logic
    (rType, qty1, qty2, finalCost, finalPrice, note)
      -- 1. Split / Consolidation (Quantity changes, no value change)
      -- Qty1 is Old Qty (currentBal), Qty2 is New Qty (newBal)
      | isSplit && netChange > 0  = ("Split", currentBal, newBal, 0, 0, "Stock Split")
      | isSplit && netChange < 0  = ("Consolidation", currentBal, newBal, 0, 0, "Consolidation")
      
      -- 2. Spin-off / Grant (Positive Change, No Cash Cost)
      | netChange > 0 && realCost < 0.01 && isEquity = 
          ("Buy", netChange, 0, estValue, mktPrice, "Spin-off/Grant (Mkt Val Est)")

      -- 3. Standard Buy (Positive Change, Paid Cash)
      | netChange > 0 = 
          let cost  = if realCost > 0 then realCost else estValue
              price = if netChange /= 0 then cost / netChange else 0
          in ("Buy", netChange, 0, cost, price, tdescription t)

      -- 4. Standard Sell (Negative Change)
      | netChange < 0 = 
          let proceeds = if realCost > 0 then realCost else estValue
              price    = if netChange /= 0 then proceeds / (abs netChange) else 0
          in ("Sell", abs netChange, 0, proceeds, price, tdescription t)

      -- 5. Fallback
      | otherwise = ("Transfer", netChange, 0, 0, 0, "Transfer")

    newRow = CsvRow (tdate t) rType qty1 finalPrice qty2 finalCost note

  in
    if null assetPostings 
      then (currentBal, rows) 
      else (newBal, newRow : rows)

-- Helper: Get Price from Oracle
getMarketValue :: PriceOracle -> Day -> Text -> Double
getMarketValue oracle date comm = 
    case MarketPrice oracle comm date of
        Nothing -> 0.0
        Just amount -> quantity amount
