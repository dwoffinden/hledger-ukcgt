{-# LANGUAGE OverloadedStrings #-}

module TestMain where

import Control.Exception (finally)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (Day, fromGregorian)
import Hledger.Data.Amount (mixedAmount, nullamt)
import Hledger.Data.Journal (nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types
  ( Amount (acommodity, aquantity),
    Posting (paccount, pamount, ptransaction),
    Transaction (tdate, tdescription, tpostings),
  )
import Hledger.Data.Valuation (PriceOracle, journalPriceOracle)
import Hledger.Ukcgt (CsvRow (..), Options(..), processTxn, runApp)
import Hledger.Utils.Regex (Regexp, toRegexCI)
import System.Directory (createDirectoryIfMissing, getCurrentDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv, setEnv, unsetEnv, withArgs)
import System.FilePath ((</>))
import System.IO.Silently (capture_)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- Helper function to make an Amount
a :: Text -> Double -> Amount
a comm qty = nullamt {acommodity = comm, aquantity = fromRational (toRational qty)}

-- Helper function to make a Posting
p :: Text -> Double -> Text -> Posting
p acct qty comm = nullposting {paccount = acct, pamount = mixedAmount $ a comm qty}

-- Helper function to create a simple Transaction
t :: Day -> Text -> [Posting] -> Transaction
t date desc postings = txn
  where
    txn = nulltransaction {tdate = date, tdescription = desc, tpostings = map setTxn postings}
    setTxn p' = p' {ptransaction = Just txn}

-- Mock Transaction for Buy (10 shares at 0.00 each)
buyTxn :: Transaction
buyTxn = t (fromGregorian 2023 1 10) "Stock purchase"
    [ p "assets:broker:GOOG" 10.0 "GOOG"
    , p "assets:bank"      (-100.0) "$"
    , p "expenses:fees"    (-5.0)   "$"
    ]

-- Mock Transaction for Sell (5 shares at 5.00 each)
sellTxn :: Transaction
sellTxn = t (fromGregorian 2023 2 15) "Stock sale"
    [ p "assets:broker:GOOG" (-5.0) "GOOG"
    , p "assets:bank"        75.0   "$"
    ]

-- Mock Transaction for Split (10 -> 20 shares, uses equity:splits)
splitTxn :: Transaction
splitTxn = t (fromGregorian 2023 3 1) "2-for-1 Split"
    [ p "assets:broker:GOOG" 10.0 "GOOG" -- The difference
    , p "equity:splits"      (-10.0) "GOOG" 
    ]

-- Test Cases
testBuyTransaction :: TestTree
testBuyTransaction = testCase "Correctly identifies a Buy and calculates cost/price" $ do
    let emptyJournal = nulljournal
        oracle = journalPriceOracle False emptyJournal
        comm = T.pack "GOOG"
        acct = T.pack "assets:broker"
        initialBal = 0.0 -- Start with 0 shares
    accountRegex <- either (assertFailure . show) return $ toRegexCI acct
    let (finalBal, rows) = processTxn oracle comm accountRegex (initialBal, []) buyTxn
        expectedRow = CsvRow (fromGregorian 2023 1 10) "Buy" 10.0 10.0 0.0 100.0 "Stock purchase"

    assertEqual "Final balance should be 10.0" 10.0 finalBal
    -- Cost is 00 (bank). Price is 100 / 10 = 0.00
    case rows of
        [row] -> do
            assertEqual "Transaction type is Buy" (rType expectedRow) (rType row)
            assertEqual "Total cost is correct" 100.0 (rCost row)
            -- Using assertBool with a small delta for floating point comparison
            assertBool "Unit price is correct (10.00)" (abs (10.00 - rPrice row) < 0.0001)
        _ -> assertFailure $ "Expected exactly one row, but got " ++ show (length rows)

testSellTransaction :: TestTree
testSellTransaction = testCase "Correctly identifies a Sell and calculates proceeds/price" $ do
    let emptyJournal = nulljournal
        oracle = journalPriceOracle False emptyJournal
        comm = T.pack "GOOG"
        acct = T.pack "assets:broker"
        initialBal = 10.0 -- Start with 10 shares
    accountRegex <- either (assertFailure . show) return $ toRegexCI acct
    let (finalBal, rows) = processTxn oracle comm accountRegex (initialBal, []) sellTxn
        -- Proceeds are $75.00. Qty sold is 5. Price is 75/5 = 5.00
        
    assertEqual "Final balance should be 5.0" 5.0 finalBal
    case rows of
        [row] -> do
            assertEqual "Transaction type is Sell" "Sell" (rType row)
            assertEqual "Quantity sold is 5.0" 5.0 (rQty1 row)
            assertEqual "Proceeds are 75.0" 75.0 (rCost row)
            assertBool "Unit price is correct (15.00)" (abs (15.00 - rPrice row) < 0.0001)
        _ -> assertFailure $ "Expected exactly one row, but got " ++ show (length rows)

testSplitTransaction :: TestTree
testSplitTransaction = testCase "Correctly identifies a Split (using running balance)" $ do
    let emptyJournal = nulljournal
        oracle = journalPriceOracle False emptyJournal
        comm = T.pack "GOOG"
        acct = T.pack "assets:broker"
        initialBal = 100.0 -- 100 shares before split
    accountRegex <- either (assertFailure . show) return $ toRegexCI acct
    let (finalBal, rows) = processTxn oracle comm accountRegex (initialBal, []) splitTxn
        -- Change is +10.0. Old: 100, New: 110
        
    assertEqual "Final balance should be 110.0" 110.0 finalBal
    case rows of
        [row] -> do
            assertEqual "Transaction type is Split" "Split" (rType row)
            assertEqual "Old Qty (rQty1) is 100.0" 100.0 (rQty1 row)
            assertEqual "New Qty (rQty2) is 110.0" 110.0 (rQty2 row)
        _ -> assertFailure $ "Expected exactly one row, but got " ++ show (length rows)

testLedgerFileEnvVar :: TestTree
testLedgerFileEnvVar = testCase "Finds journal file from LEDGER_FILE env var" $
  inTempDirectory "test-env-var" $ \tmpDir -> do
    let journalPath = tmpDir </> "test.journal"
        journalContent = T.unlines [
          "2025-01-15 buy goog",
          "  assets:broker:goog  1 GOOG @ $10",
          "  assets:cash        $-10"
          ]
    TIO.writeFile journalPath journalContent
    setEnv "LEDGER_FILE" journalPath
    -- The commodity and account args here must match the journal content
    let opts = Options
          { journalFile = Nothing -- Rely on LEDGER_FILE
          , commodity = "GOOG"
          , account = "assets:broker:goog"
          }
    output <- capture_ $ runApp opts
    let expectedRow = "2025-01-15,Buy,1.0000,10.0000,0.0000,,0,buy goog"
    assertBool ("Output contains the correct row: " ++ T.unpack expectedRow) (expectedRow `T.isInfixOf` T.pack output)
    unsetEnv "LEDGER_FILE"

testDefaultJournalFile :: TestTree
testDefaultJournalFile = testCase "Finds journal file from ~/.hledger.journal" $
  inTempDirectory "test-default-journal" $ \tmpDir -> do
    -- Note: inTempDirectory sets HOME to tmpDir
    let journalPath = tmpDir </> ".hledger.journal"
        journalContent = T.unlines [
          "2025-02-20 sell msft",
          "  assets:broker:msft  -10 MSFT @ $200",
          "  assets:cash         $2000"
          ]
    TIO.writeFile journalPath journalContent
    -- Make sure LEDGER_FILE is not set, so it falls back to the default path
    unsetEnv "LEDGER_FILE"
    
    let opts = Options
          { journalFile = Nothing
          , commodity = "MSFT"
          , account = "assets:broker:msft"
          }
    output <- capture_ $ runApp opts
    
    let expectedRow = "2025-02-20,Sell,10.0000,200.0000,0.0000,,0,sell msft"
    assertBool ("Output contains the correct row from default journal: " ++ T.unpack expectedRow) (expectedRow `T.isInfixOf` T.pack output)

inTempDirectory :: FilePath -> (FilePath -> IO ()) -> IO ()
inTempDirectory name action = do
  currentDir <- getCurrentDirectory
  let tmpDir = currentDir </> name
  createDirectoryIfMissing True tmpDir
  oldHome <- lookupEnv "HOME"
  setEnv "HOME" tmpDir -- Temporarily set HOME to the temp directory
  action tmpDir `finally` do
    removeDirectoryRecursive tmpDir
    maybe (return ()) (setEnv "HOME") oldHome

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "hledger-ukcgt Core Tests" 
  [ testBuyTransaction
  , testSellTransaction
  , testSplitTransaction
  , testLedgerFileEnvVar
  , testDefaultJournalFile
  ]

