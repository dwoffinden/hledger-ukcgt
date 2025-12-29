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
import qualified Hledger.Ukcgt as Lib
import Hledger.Utils.Regex (Regexp, toRegexCI')
import System.Directory (createDirectoryIfMissing, getCurrentDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv, setEnv, unsetEnv)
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

-- Mock Transaction for Buy (10 shares at $10.00 each)
buyTxn :: Transaction
buyTxn = t (fromGregorian 2023 1 10) "Stock purchase"
    [ p "assets:broker:GOOG" 10.0 "GOOG"
    , p "expenses:fees"      5.0 "$"
    , p "assets:bank"      (-105.0) "$"
    ]

-- Mock Transaction for Sell (5 shares at $15.00 each)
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
        acctStr = "assets:broker"
        feesStr = "^expenses"
        initialBal = 0.0 -- Start with 0 shares
    let accountRegex = toRegexCI' acctStr
    let feesAcctRegex = toRegexCI' feesStr
    let (finalBal, rows) = Lib.processTxn oracle comm accountRegex feesAcctRegex (initialBal, []) buyTxn
        expectedRow = Lib.CsvRow (fromGregorian 2023 1 10) "Buy" 10.0 10.50 0.0 105.0 5.0 "Stock purchase"

    assertEqual "Final balance should be 10.0" 10.0 finalBal
    -- Cost is $100 (bank) + $5 (fees) = $105. Price is 105 / 10 = $10.50
    case rows of
        [row] -> do
            assertEqual "Transaction type is Buy" (Lib.rType expectedRow) (Lib.rType row)
            assertEqual "Total cost is correct" 105.0 (Lib.rCost row)
            assertEqual "Total fees are correct" 5.0 (Lib.rExpenses row)
            -- Using assertBool with a small delta for floating point comparison
            assertBool "Unit price is correct (10.50)" (abs (10.50 - Lib.rPrice row) < 0.0001)
        _ -> assertFailure $ "Expected exactly one row, but got " ++ show (length rows)

testSellTransaction :: TestTree
testSellTransaction = testCase "Correctly identifies a Sell and calculates proceeds/price" $ do
    let emptyJournal = nulljournal
        oracle = journalPriceOracle False emptyJournal
        comm = T.pack "GOOG"
        acctStr = "assets:broker"
        feesStr = "^expenses"
        initialBal = 10.0 -- Start with 10 shares
    let accountRegex = toRegexCI' acctStr
    let feesAcctRegex = toRegexCI' feesStr
    let (finalBal, rows) = Lib.processTxn oracle comm accountRegex feesAcctRegex (initialBal, []) sellTxn
        -- Proceeds are $75.00. Qty sold is 5. Price is 75/5 = $15.00
        
    assertEqual "Final balance should be 5.0" 5.0 finalBal
    case rows of
        [row] -> do
            assertEqual "Transaction type is Sell" "Sell" (Lib.rType row)
            assertEqual "Quantity sold is 5.0" 5.0 (Lib.rQty1 row)
            assertEqual "Proceeds are 75.0" 75.0 (Lib.rCost row)
            assertEqual "Total fees are correct" 0.0 (Lib.rExpenses row) -- No fees in this transaction
            assertBool "Unit price is correct (15.00)" (abs (15.00 - Lib.rPrice row) < 0.0001)
        _ -> assertFailure $ "Expected exactly one row, but got " ++ show (length rows)

testSplitTransaction :: TestTree
testSplitTransaction = testCase "Correctly identifies a Split (using running balance)" $ do
    let emptyJournal = nulljournal
        oracle = journalPriceOracle False emptyJournal
        comm = T.pack "GOOG"
        acctStr = "assets:broker"
        feesStr = "^expenses"
        initialBal = 100.0 -- 100 shares before split
    let accountRegex = toRegexCI' acctStr
    let feesAcctRegex = toRegexCI' feesStr
    let (finalBal, rows) = Lib.processTxn oracle comm accountRegex feesAcctRegex (initialBal, []) splitTxn
        -- Change is +10.0. Old: 100, New: 110
        
    assertEqual "Final balance should be 110.0" 110.0 finalBal
    case rows of
        [row] -> do
            assertEqual "Transaction type is Split" "Split" (Lib.rType row)
            assertEqual "Old Qty (rQty1) is 100.0" 100.0 (Lib.rQty1 row)
            assertEqual "New Qty (rQty2) is 110.0" 110.0 (Lib.rQty2 row)
            assertEqual "Total fees are correct" 0.0 (Lib.rExpenses row) -- No fees in this transaction
        _ -> assertFailure $ "Expected exactly one row, but got " ++ show (length rows)

testLedgerFileEnvVar :: TestTree
testLedgerFileEnvVar = testCase "Finds journal file from LEDGER_FILE env var" $
  inTempDirectory "test-env-var" $ \tmpDir -> do
    let journalPath = tmpDir </> "test.journal"
        journalContent = T.unlines [
          "2025-01-15 buy goog",
          "  assets:broker:goog   1 GOOG @ $10.00",
          "  expenses:fees        $0.50",
          "  assets:cash          $-10.50"
          ]
    TIO.writeFile journalPath journalContent
    setEnv "LEDGER_FILE" journalPath
    
    let accountRegex = toRegexCI' "assets:broker:goog"
    let feesAcctRegex = toRegexCI' "^expenses"
    let opts = Lib.Options
          { Lib.journalFile = Nothing -- Rely on LEDGER_FILE
          , Lib.commodity = "GOOG"
          , Lib.accountRegex = accountRegex
          , Lib.feesAcctRegex = feesAcctRegex
          }
    output <- capture_ $ Lib.runApp opts
    let expectedOutput = T.unlines [
            "Date,Type,Amount,Price,Amount2,Price2,Expenses,Notes",
            "2025-01-15,Buy,1.0000,10.5000,0.0000,,0.5000,buy goog"
            ]
    assertEqual "Output should match expected CSV" expectedOutput (T.pack output)
    unsetEnv "LEDGER_FILE"

testDefaultJournalFile :: TestTree
testDefaultJournalFile = testCase "Finds journal file from ~/.hledger.journal" $
  inTempDirectory "test-default-journal" $ \tmpDir -> do
    -- Note: inTempDirectory sets HOME to tmpDir
    let journalPath = tmpDir </> ".hledger.journal"
        journalContent = T.unlines [
          "2025-02-20 sell msft",
          "  assets:broker:msft  -10 MSFT @ $200",
          "  expenses:fees        $2.00",
          "  assets:cash         $1998.00"
          ]
    TIO.writeFile journalPath journalContent
    -- Make sure LEDGER_FILE is not set, so it falls back to the default path
    unsetEnv "LEDGER_FILE"
    
    let accountRegex = toRegexCI' "assets:broker:msft"
    let feesAcctRegex = toRegexCI' "^expenses"
    let opts = Lib.Options
          { Lib.journalFile = Nothing
          , Lib.commodity = "MSFT"
          , Lib.accountRegex = accountRegex
          , Lib.feesAcctRegex = feesAcctRegex
          }
    output <- capture_ $ Lib.runApp opts
    
    let expectedOutput = T.unlines [
            "Date,Type,Amount,Price,Amount2,Price2,Expenses,Notes",
            "2025-02-20,Sell,10.0000,199.8000,0.0000,,2.0000,sell msft"
            ]
    assertEqual "Output should match expected CSV" expectedOutput (T.pack output)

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
