{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TestMain where

import Control.Exception (finally)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (Day, fromGregorian)
import Hledger.Data.Amount (mixedAmount, nullamt)
import Hledger.Data.Journal (addTransaction, nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types
  ( Amount (acommodity, aquantity),
    Journal (..),
    Posting (paccount, pamount, ptransaction),
    PriceDirective (..),
    Quantity,
    Transaction (tdate, tdescription, tpostings),
    nullsourcepos,
  )
import Hledger.Data.Valuation (PriceOracle, journalPriceOracle)
import Hledger.Ukcgt (CgtRow (..))
import qualified Hledger.Ukcgt as Lib
import Hledger.Utils.Regex (Regexp, toRegexCI')
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

-- Helper to mock output for runApp
withMockedOutput :: ((Text -> IO ()) -> IO a) -> IO (IORef [Text], a)
withMockedOutput action = do
  ref <- newIORef []
  let mockPutStrLn text = modifyIORef ref (\ls -> ls ++ [text])
  result <- action mockPutStrLn
  return (ref, result)

-- Helper for approximate equality assertions
assertApproxEqual :: (Show a, Ord a, Num a) => String -> a -> a -> a -> Assertion
assertApproxEqual msg expected actual delta =
  assertBool
    (msg ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    (abs (expected - actual) < delta)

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

-- Helper for creating a PriceDirective
price :: Day -> Text -> Text -> Double -> PriceDirective
price date fromComm toComm qty =
  PriceDirective
    { pdsourcepos = nullsourcepos,
      pddate = date,
      pdcommodity = fromComm,
      pdamount = a toComm qty
    }

-- Mock Transaction for Buy (10 shares at $10.00 each)
buyTxn :: Transaction
buyTxn =
  t
    (fromGregorian 2023 1 10)
    "Stock purchase"
    [ p "assets:broker:GOOG" 10.0 "GOOG",
      p "expenses:fees" 5.0 "£",
      p "assets:bank" (-105.0) "£"
    ]

-- Mock Transaction for Sell (5 shares at $15.00 each)
sellTxn :: Transaction
sellTxn =
  t
    (fromGregorian 2023 2 15)
    "Stock sale"
    [ p "assets:broker:GOOG" (-5.0) "GOOG",
      p "assets:bank" 75.0 "£"
    ]

-- Mock Transaction for Split (10 -> 20 shares, uses equity:splits)
splitTxn :: Transaction
splitTxn =
  t
    (fromGregorian 2023 3 1)
    "2-for-1 Split"
    [ p "assets:broker:GOOG" 10.0 "GOOG", -- The difference
      p "equity:splits" (-10.0) "GOOG"
    ]

-- Mock Transaction for Buy with Stamp Duty (10 shares at $10.00 each + $0.25 stamp duty)
stampDutyTxn :: Transaction
stampDutyTxn =
  t
    (fromGregorian 2023 4 1)
    "Stock purchase with stamp duty"
    [ p "assets:broker:GOOG" 10.0 "GOOG",
      p "expenses:fees" 5.0 "£",
      p "expenses:taxes" 0.25 "£",
      p "assets:bank" (-105.25) "£"
    ]

-- Test Cases
testBuyTransaction :: TestTree
testBuyTransaction = testCase "Correctly identifies a Buy and creates a TradeRow" $ do
  let journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      acctStr = "assets:broker"
      feesStr = "^expenses:fees"
      sdStr = "^expenses:taxes"
      initialBal = 0 -- Start with 0 shares
  let accountRegex = toRegexCI' acctStr
  let feesAcctRegex = toRegexCI' feesStr
  let stampDutyAcctRegex = toRegexCI' sdStr
  let (finalBal, rows) = Lib.processTxn oracle comm "£" accountRegex feesAcctRegex stampDutyAcctRegex (initialBal, []) buyTxn

  assertEqual "Final balance should be 10.0" 10.0 finalBal
  -- Cost is £105. Price is 105 / 10 = £10.50
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Buy" "Buy" trType
      assertEqual "Quantity is correct" 10.0 trQty
      assertApproxEqual "Unit price is correct (10.0)" 10.0 trPrice 0.0001
      assertEqual "Total fees are correct" 5.0 trExpenses
      assertEqual "Total tax is correct" 0 trTax -- No explicit tax in buyTxn
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testSellTransaction :: TestTree
testSellTransaction = testCase "Correctly identifies a Sell and creates a TradeRow" $ do
  let journal = addTransaction sellTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      acctStr = "assets:broker"
      feesStr = "^expenses:fees"
      sdStr = "^expenses:taxes"
      initialBal = 10.0 -- Start with 10 shares
  let accountRegex = toRegexCI' acctStr
  let feesAcctRegex = toRegexCI' feesStr
  let stampDutyAcctRegex = toRegexCI' sdStr
  let (finalBal, rows) = Lib.processTxn oracle comm "£" accountRegex feesAcctRegex stampDutyAcctRegex (initialBal, []) sellTxn

  assertEqual "Final balance should be 5.0" 5.0 finalBal
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Sell" "Sell" trType
      assertEqual "Quantity sold is 5.0" 5.0 trQty
      assertApproxEqual "Unit price is correct (15.00)" 15.00 trPrice 0.0001
      assertEqual "Total fees are correct" 0.0 trExpenses -- No fees in this transaction
      assertEqual "Total tax is correct" 0 trTax -- No explicit tax in sellTxn
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testSplitTransaction :: TestTree
testSplitTransaction = testCase "Correctly identifies a Split and creates a RestructuringRow" $ do
  let journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      acctStr = "assets:broker"
      feesStr = "^expenses:fees"
      sdStr = "^expenses:taxes"
      initialBal = 100.0 -- 100 shares before split
      accountRegex = toRegexCI' acctStr
      feesAcctRegex = toRegexCI' feesStr
      stampDutyAcctRegex = toRegexCI' sdStr

  let (finalBal, rows) = Lib.processTxn oracle comm "£" accountRegex feesAcctRegex stampDutyAcctRegex (initialBal, []) splitTxn

  assertEqual "Final balance should be 110.0" 110.0 finalBal
  case rows of
    [RestructuringRow {..}] -> do
      assertEqual "Old Qty is 100.0" 100.0 rrOldQty
      assertEqual "New Qty is 110.0" 110.0 rrNewQty
    _ -> assertFailure $ "Expected exactly one RestructuringRow, but got " ++ show (length rows)

testStampDutyTransaction :: TestTree
testStampDutyTransaction = testCase "Correctly identifies a Buy with Stamp Duty" $ do
  let journal = addTransaction stampDutyTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      acctStr = "assets:broker"
      feesStr = "^expenses:fees"
      sdStr = "^expenses:taxes"
      initialBal = 0 -- Start with 0 shares
      accountRegex = toRegexCI' acctStr
      feesAcctRegex = toRegexCI' feesStr
      stampDutyAcctRegex = toRegexCI' sdStr

  let (finalBal, rows) = Lib.processTxn oracle comm "£" accountRegex feesAcctRegex stampDutyAcctRegex (initialBal, []) stampDutyTxn

  assertEqual "Final balance should be 10.0" 10.0 finalBal
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Buy" "Buy" trType
      assertEqual "Quantity is correct" 10.0 trQty
      assertApproxEqual "Unit price is correct (10.0)" 10.0 trPrice 0.0001
      assertEqual "Total fees are correct" 5.0 trExpenses
      assertEqual "Total tax is correct" 0.25 trTax -- Explicit tax from transaction
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testLedgerFileEnvVar :: TestTree
testLedgerFileEnvVar = testCase "Finds journal file from LEDGER_FILE env var and formats Buy correctly" $
  withSystemTempDirectory "test-env-var" $ \tmpDir -> do
    let journalPath = tmpDir </> "test.journal"
        journalContent =
          T.unlines
            [ "2025-01-15 buy goog",
              "  assets:broker:goog   1 GOOG @ £10.00",
              "  expenses:fees        £0.50",
              "  assets:cash          £-10.50"
            ]
    TIO.writeFile journalPath journalContent
    setEnv "LEDGER_FILE" journalPath
    let accountRegex = toRegexCI' "assets:broker:goog"
        feesAcctRegex = toRegexCI' "^expenses:fees"
        stampDutyAcctRegex = toRegexCI' "^expenses:taxes"
        opts =
          Lib.Options
            { Lib.journalFile = Nothing,
              Lib.commodity = "GOOG",
              Lib.targetCurrency = "£",
              Lib.accountRegex = accountRegex,
              Lib.feesAcctRegex = feesAcctRegex,
              Lib.stampDutyAcctRegex = stampDutyAcctRegex
            }

    (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
    output <- readIORef outputRef

    let expectedOutput =
          T.unlines
            [ "Type,Date,Company,Shares,Price,Charges,Tax",
              "BUY,15/01/2025,GOOG,1.0000,10.0000,0.5000,0.0000"
            ]
    assertEqual "Output should match expected cgtcalculator CSV format for a Buy" expectedOutput (T.unlines output)
    unsetEnv "LEDGER_FILE"

testDefaultJournalFile :: TestTree
testDefaultJournalFile = testCase "Finds journal file from ~/.hledger.journal and formats Sell correctly" $
  withSystemTempDirectory "test-default-journal" $ \tmpDir -> do
    withHomeDirectory tmpDir $ do
      let journalPath = tmpDir </> ".hledger.journal"
          journalContent =
            T.unlines
              [ "2025-02-20 sell msft",
                "  assets:broker:msft  -10 MSFT @ £200",
                "  expenses:fees        £2.00",
                "  assets:cash         £1998.00"
              ]
      TIO.writeFile journalPath journalContent
      -- Make sure LEDGER_FILE is not set, so it falls back to the default path
      unsetEnv "LEDGER_FILE"
      let accountRegex = toRegexCI' "assets:broker:msft"
          feesAcctRegex = toRegexCI' "^expenses:fees"
          stampDutyAcctRegex = toRegexCI' "^expenses:taxes"
          opts =
            Lib.Options
              { Lib.journalFile = Nothing,
                Lib.commodity = "MSFT",
                Lib.targetCurrency = "£",
                Lib.accountRegex = accountRegex,
                Lib.feesAcctRegex = feesAcctRegex,
                Lib.stampDutyAcctRegex = stampDutyAcctRegex
              }

      (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
      output <- readIORef outputRef

      let expectedOutput =
            T.unlines
              [ "Type,Date,Company,Shares,Price,Charges,Tax",
                "SELL,20/02/2025,MSFT,10.0000,200.0000,2.0000,0.0000"
              ]
      assertEqual "Output should match expected cgtcalculator CSV format for a Sell" expectedOutput (T.unlines output)

testSplitTransactionOutput :: TestTree
testSplitTransactionOutput = testCase "Correctly formats a Split transaction for output" $ do
  let commodity = "GOOG"
      accountRegex = toRegexCI' "assets:broker:GOOG"
      feesAcctRegex = toRegexCI' "^expenses:fees"
      stampDutyAcctRegex = toRegexCI' "^expenses:taxes"
      journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal
      initialBal = 100.0

  -- Manually process the transaction
  let (_, rows) = Lib.processTxn oracle commodity "£" accountRegex feesAcctRegex stampDutyAcctRegex (initialBal, []) splitTxn

  output <- case rows of
    [row] -> return $ Lib.rowToLine row
    _ -> assertFailure $ "expected one row, but got" ++ show (length rows)
  -- Expected factor = new/old = 110/100 = 1.1
  let expectedOutput = "R,01/03/2023,GOOG,1.100000"
  assertEqual "Split transaction output format is correct" expectedOutput output

testFxTransaction :: TestTree
testFxTransaction = testCase "Correctly converts currency for a sale" $ do
  let fxTxn =
        t
          (fromGregorian 2025 9 25)
          "Sell GOOG"
          [ p "assets:broker:GOOG" (-10.0) "GOOG",
            p "assets:broker:cash" 1000.0 "$"
          ]
      -- Journal with a price directive for $ to £ conversion
      journal =
        nulljournal
          { jtxns = [fxTxn],
            jpricedirectives = [price (fromGregorian 2025 9 25) "$" "£" 0.80]
          }
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      acctStr = "assets:broker"
      feesStr = "^expenses:fees"
      sdStr = "^expenses:taxes"
      initialBal = 10.0 -- Assume 10 shares initially for a sell
      accountRegex = toRegexCI' acctStr
      feesAcctRegex = toRegexCI' feesStr
      stampDutyAcctRegex = toRegexCI' sdStr
  let (finalBal, rows) = Lib.processTxn oracle comm "£" accountRegex feesAcctRegex stampDutyAcctRegex (initialBal, []) fxTxn

  assertEqual "Final balance should be 0.0" 0.0 finalBal
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Sell" "Sell" trType
      assertEqual "Quantity sold is correct" 10.0 trQty
      assertApproxEqual "Unit price is correct (80.00)" 80.00 trPrice 0.0001
      -- \$1000 * £0.80/$ = £800. £800 / 10 shares = £80.00
      assertEqual "Total fees are correct" 0.0 trExpenses
      assertEqual "Total tax is correct" 0 trTax
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

withHomeDirectory :: FilePath -> IO () -> IO ()
withHomeDirectory tmpDir action = do
  oldHome <- lookupEnv "HOME"
  setEnv "HOME" tmpDir
  action `finally` maybe (return ()) (setEnv "HOME") oldHome

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "hledger-ukcgt Core Tests"
    [ testBuyTransaction,
      testSellTransaction,
      testSplitTransaction,
      testLedgerFileEnvVar,
      testDefaultJournalFile,
      testSplitTransactionOutput,
      testStampDutyTransaction,
      testFxTransaction
    ]
