{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TestMain where

import Control.Exception (finally)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (Day, fromGregorian)
import Hledger.Data.Amount (mixedAmount, nullamt)
import Hledger.Data.Journal (addTransaction, nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types
  ( Amount (acommodity, acost, aquantity),
    AmountCost (..),
    Journal (..),
    Posting (paccount, pamount, ptransaction),
    PriceDirective (..),
    Quantity,
    Transaction (tdate, tdescription, tpostings),
    nullsourcepos,
  )
import Hledger.Data.Valuation (PriceOracle, journalPriceOracle)
import Hledger.Read (readJournal'')
import Hledger.Ukcgt (CgtRow (..))
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import Hledger.Utils.Regex (Regexp, toRegexCI')
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Text.Printf (printf)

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
a :: Text -> Quantity -> Amount
a comm qty = nullamt {acommodity = comm, aquantity = qty}

-- Helper function to make a Posting
p :: Text -> Quantity -> Text -> Posting
p acct qty comm = nullposting {paccount = acct, pamount = mixedAmount $ a comm qty}

-- Helper function to create a simple Transaction
t :: Day -> Text -> [Posting] -> Transaction
t date desc postings = txn
  where
    txn = nulltransaction {tdate = date, tdescription = desc, tpostings = map setTxn postings}
    setTxn p' = p' {ptransaction = Just txn}

-- Helper for creating a PriceDirective
price :: Day -> Text -> Text -> Quantity -> PriceDirective
price date fromComm toComm qty =
  PriceDirective
    { pdsourcepos = nullsourcepos,
      pddate = date,
      pdcommodity = fromComm,
      pdamount = a toComm qty
    }

feesAcctRegex = toRegexCI' "^expenses:fees"

stampDutyAcctRegex = toRegexCI' "^expenses:taxes"

defaultOptions :: Lib.Options
defaultOptions =
  Lib.Options
    { Lib.journalFile = Nothing,
      Lib.commodities = [],
      Lib.targetCurrency = "£",
      Lib.accountQuery = Lib.defaultAccountQuery,
      Lib.feesAcctRegex = feesAcctRegex,
      Lib.stampDutyAcctRegex = stampDutyAcctRegex,
      Lib.outputFormat = Lib.OutputText,
      Lib.hledgerDebug = Nothing
    }

-- Test Cases
testBuyTransaction :: TestTree
testBuyTransaction = testCase "Correctly identifies a Buy and creates a TradeRow" $ do
  -- Mock Transaction for Buy (10 shares at $10.00 each)
  let buyTxn :: Transaction
      buyTxn =
        t
          (fromGregorian 2023 1 10)
          "Stock purchase"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "expenses:fees" 5 "£",
            p "assets:bank" (-105) "£"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      initialBals = Map.empty
  let opts = defaultOptions {Lib.commodities = [comm]}

  let (finalBals, rows) =
        Lib.processTxn
          oracle
          opts
          (initialBals, [])
          buyTxn

  assertEqual "Final balance should be 10" 10 (Map.findWithDefault 0 comm finalBals)
  -- Cost is £105. Price is 105 / 10 = £10.50
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Buy" Lib.Buy trType
      assertEqual "Quantity is correct" 10 trQty
      assertApproxEqual "Unit price is correct (10)" 10 trPrice 0.0001
      assertEqual "Gross amount is exact (100)" 100 trGrossAmount
      assertEqual "Total fees are correct" 5 trExpenses
      assertEqual "Total tax is correct" 0 trTax -- No explicit tax in buyTxn
      assertEqual "Balance is correct" 10 trBalance
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testExactGrossAmountRepeatingDecimal :: TestTree
testExactGrossAmountRepeatingDecimal = testCase "Preserves exact trGrossAmount for @@ total cost with repeating decimal price" $ do
  let buyTxn =
        t
          (fromGregorian 2021 1 1)
          "Buy 14000 TOKENE for £200000"
          [ (p "assets:crypto" 14000 "TOKENE")
              { pamount =
                  mixedAmount
                    (a "TOKENE" 14000)
                      { acost = Just $ TotalCost (a "£" 200000)
                      }
              },
            p "assets:cash" (-200000) "£"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["TOKENE"]}
      (_, rows) = Lib.processTxn oracle opts (Map.empty, []) buyTxn
  case rows of
    [TradeRow {..}] ->
      assertEqual "Exact gross amount preserved without division rounding" 200000 trGrossAmount
    _ -> assertFailure $ "Expected one TradeRow, got " ++ show (length rows)

testTextOutputScaffold :: TestTree
testTextOutputScaffold =
  testGroup
    "Plain-text report rendering (-o text)"
    [ testCase "Runs default OutputText via runApp with summary before disposals" $ do
        let opts =
              defaultOptions
                { Lib.journalFile = Just "test/fixtures/hmrc-cg51590-example1.journal",
                  Lib.commodities = ["ACME"]
                }
        (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
        outputLines <- readIORef outputRef
        let fullText = T.unlines outputLines
        assertBool "Header mentions commodity" (T.isInfixOf "UK Capital Gains Tax Report: ACME" fullText)
        assertBool "Contains multi-year overview table" (T.isInfixOf "Overview Across Tax Years:" fullText)
        assertBool "Contains 2021/22 header" (T.isInfixOf "=== Tax Year 2021/22 (2021-04-06 to 2022-04-05) ===" fullText)
        assertBool
          "Contains cross-year B&B closing pool note"
          (T.isInfixOf "(held on 2022-04-05: 500 ACME; 2000 ACME matched via B&B after 5 April)" fullText)
        assertBool
          "Contains B&B piece with per-share rate"
          (T.isInfixOf "30-day B&B (2022-04-07): 2000 ACME (cost £6,790.00) [@ £3.40/share]" fullText)
        assertBool "Contains AEA £12,300" (T.isInfixOf "Annual Exempt Amount: £12,300.00" fullText)
        assertBool "Contains single-commodity footnote" (T.isInfixOf "(* assuming no other chargeable disposals or losses)" fullText)
        assertBool
          "Contains final S104 pool with per-share rate"
          (T.isInfixOf "Final Section 104 pool: 300 ACME (cost £444.00) [@ £1.48/share]" fullText)
        -- Summary appears before Disposals
        let (beforeSummary, _) = T.breakOn "Summary:" fullText
            (beforeDisposals, _) = T.breakOn "Disposals:\n  1." fullText
        assertBool "Summary precedes Disposals breakdown" (T.length beforeSummary < T.length beforeDisposals),
      testCase "formatMoney and formatShareQty handle edge cases cleanly" $ do
        assertEqual "Thousands commas" "£258,000.00" (Calc.formatMoney "£" 258000)
        assertEqual "Negative sterling" "-£1,416.67" (Calc.formatMoney "£" (negate (4250 / 3)))
        assertEqual "Tiny negative rounds to £0.00 without minus sign" "£0.00" (Calc.formatMoney "£" (negate (1 / 10000)))
        assertEqual "Alphabetic currency code adds space" "-GBP 19.64" (Calc.formatMoney "GBP" (negate (1964 / 100)))
        assertEqual "Integer share qty" "14" (Calc.formatShareQty 14)
        assertEqual "Trailing zero integer share qty" "10" (Calc.formatShareQty 10)
        assertEqual "Fractional share qty" "2.5" (Calc.formatShareQty (5 / 2))
        assertEqual "8-dp satoshi share qty" "0.00000001" (Calc.formatShareQty (1 / 100000000))
        assertEqual "Zero share qty" "0" (Calc.formatShareQty 0),
      testCase "renderTextReport handles buy-only journals, non-sterling currencies, and errors" $ do
        let buyOnly =
              [ TradeRow
                  (fromGregorian 2024 6 1)
                  Lib.Buy
                  "GOOG"
                  10
                  100
                  1000
                  5
                  0
                  10
                  "Buy"
              ]
        case Calc.renderTextReport "GOOG" "£" buyOnly of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Notes no disposals" (T.isInfixOf "No disposals recorded." txt)
            assertBool "Omits multi-year overview when 0 disposal years" (not (T.isInfixOf "Overview Across Tax Years:" txt))
            assertBool "Shows final pool" (T.isInfixOf "Final Section 104 pool: 10 GOOG (cost £1,005.00) [@ £100.50/share]" txt)
        let sellUsd =
              buyOnly
                ++ [ TradeRow
                       (fromGregorian 2024 7 1)
                       Lib.Sell
                       "GOOG"
                       5
                       150
                       750
                       0
                       0
                       5
                       "Sell"
                   ]
        case Calc.renderTextReport "GOOG" "$" sellUsd of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Omits multi-year overview on single tax year" (not (T.isInfixOf "Overview Across Tax Years:" txt))
            assertBool
              "Marks AEA n/a for non-GBP currency"
              (T.isInfixOf "Annual Exempt Amount: n/a (target currency is not GBP/£)" txt)
        let badSell =
              [ TradeRow
                  (fromGregorian 2024 7 1)
                  Lib.Sell
                  "GOOG"
                  5
                  150
                  750
                  0
                  0
                  (-5)
                  "Oversell"
              ]
        case Calc.renderTextReport "GOOG" "£" badSell of
          Left err -> assertBool "Mentions insufficient shares" ("cannot match" `T.isInfixOf` T.pack err)
          Right _ -> assertFailure "Expected Left error on oversell",
      testCase "renderTextReport renders 2024/25 Budget rate split, corporate actions, loss note, and rounding note" $ do
        let rows2024Split =
              [ mkTradeRow (fromGregorian 2023 5 1) Lib.Buy "GOOG" 10 1000 0,
                RestructuringRow (fromGregorian 2023 7 1) "GOOG" 10 20, -- orphan corporate action in 2023/24
                RestructuringRow (fromGregorian 2024 5 1) "GOOG" 20 10, -- 1:2 consolidation in 2024/25
                mkTradeRow (fromGregorian 2024 10 29) Lib.Sell "GOOG" 2 300 0, -- pre-Budget gain £100
                mkTradeRow (fromGregorian 2024 10 30) Lib.Sell "GOOG" 3 600 0, -- post-Budget gain £300
                mkTradeRow (fromGregorian 2025 4 5) Lib.Sell "GOOG" 5 500 0 -- zero gain, empties pool
              ]
        case Calc.renderTextReport "GOOG" "£" rows2024Split of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Shows pre-Budget 2024/25 gains" (T.isInfixOf "to 29 Oct 2024:     £100.00 (pre-Budget rate period)" txt)
            assertBool "Shows post-Budget 2024/25 gains" (T.isInfixOf "from 30 Oct 2024:   £300.00 (post-Budget rate period)" txt)
            assertBool
              "Shows in-year consolidation"
              (T.isInfixOf "2024-05-01: 1:2 consolidation (S104 pool: 20 -> 10 GOOG, cost £1,000.00 unchanged)" txt)
            assertBool
              "Shows orphan corporate action in year without disposals"
              (T.isInfixOf "Corporate actions (in tax years without disposals):" txt)
            assertBool
              "Shows 2:1 split line"
              (T.isInfixOf "2023-07-01: 2:1 split (S104 pool: 10 -> 20 GOOG, cost £1,000.00 unchanged)" txt)
            assertBool
              "Omits [@ .../share] on empty 0-share pool"
              (T.isInfixOf "Final Section 104 pool: 0 GOOG (cost £0.00)" txt && not (T.isInfixOf "0 GOOG (cost £0.00) [@" txt))
        -- Net-loss carry-forward callout + penny-rounding drift note (two 1/3-penny gains summing to 2/3p = £0.01)
        let rowsDriftAndLoss =
              [ mkTradeRow (fromGregorian 2023 6 1) Lib.Buy "GOOG" 3 10 0,
                mkTradeRow (fromGregorian 2023 7 1) Lib.Sell "GOOG" 1 3.337 0, -- cost 3.3333..., gain +0.00366... -> rounds to £0.00
                mkTradeRow (fromGregorian 2023 7 2) Lib.Sell "GOOG" 1 3.337 0, -- cost 3.3333..., gain +0.00366... -> sum +0.00733 -> £0.01!
                mkTradeRow (fromGregorian 2024 6 1) Lib.Sell "GOOG" 1 1 0 -- loss -£2.33 in 2024/25
              ]
        case Calc.renderTextReport "GOOG" "£" rowsDriftAndLoss of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool
              "Shows penny-rounding drift note when rounded disposal sums differ from exact total"
              (T.isInfixOf "(Note: year totals sum exact unrounded figures before rounding to pence)" txt)
            assertBool
              "Shows loss carry-forward note on net-loss year"
              (T.isInfixOf "(Net loss of £2.33 available to claim/carry forward; prior-year losses are not deducted above)" txt)
    ]

testCgtCalcBuyAsTransfer :: TestTree
testCgtCalcBuyAsTransfer = testCase "Correctly formats a Buy as TRANSFER for cgt-calc" $ do
  let buyTxn :: Transaction
      buyTxn =
        t
          (fromGregorian 2023 1 10)
          "Stock purchase"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "assets:bank" (-100) "GBP"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
  let opts = defaultOptions {Lib.commodities = [comm], Lib.targetCurrency = T.pack "GBP", Lib.outputFormat = Lib.OutputKapjiCgtCalc}

  let (_, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.empty, [])
          buyTxn

  output <- case rows of
    [row] -> return $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got" ++ show (length rows)
  -- 10 GOOG for £10 each. Total cost = 100
  let expectedOutput =
        T.unlines
          [ "2023-01-10,TRANSFER,,1,100,0.00,GBP",
            "2023-01-10,BUY,GOOG,10.000,10.00000000,0.0000,GBP"
          ]
  assertEqual "cgt-calc Buy with cash transfer output format is correct" expectedOutput output

testCgtCalcTransferFullPrecision :: TestTree
testCgtCalcTransferFullPrecision = testCase "Preserves 11-dp product in cgt-calc TRANSFER for fractional qty * 8-dp price" $ do
  -- Reproduces the -8.0E-10 GBP negative balance error in cgt-calc when a
  -- fractional share quantity (1.59, 3 dp) multiplied by an 8-dp unit price
  -- (657.27837112) produces a 10/11-dp amount (1045.0726100808) that would
  -- be truncated if TRANSFER used %.8f.
  let buyTxn :: Transaction
      buyTxn =
        t
          (fromGregorian 2017 3 25)
          "Fractional stock purchase"
          [ p "assets:broker:GOOG" 1.59 "GOOG",
            p "assets:bank" (-1045.0726100808) "GBP"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"], Lib.targetCurrency = "GBP", Lib.outputFormat = Lib.OutputKapjiCgtCalc}
      (_, rows) = Lib.processTxn oracle opts (Map.empty, []) buyTxn
  output <- case rows of
    [row] -> return $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  let expectedOutput =
        T.unlines
          [ "2017-03-25,TRANSFER,,1,1045.0726100808,0.00,GBP",
            "2017-03-25,BUY,GOOG,1.590,657.27837112,0.0000,GBP"
          ]
  assertEqual "cgt-calc TRANSFER preserves full 11-dp product" expectedOutput output

  -- Also verify 8-dp crypto quantities and targetCurrencyIsoCode ("$" -> "USD")
  let satoshiRow =
        TradeRow
          { trDate = fromGregorian 2024 3 10,
            trType = Lib.Buy,
            trCommodity = "BTC",
            trQty = 0.00012345,
            trPrice = 50000,
            trGrossAmount = 6.1725,
            trExpenses = 0,
            trTax = 0,
            trBalance = 0.00012345,
            trNotes = "Micro BTC buy"
          }
  assertEqual
    "cgt-calc preserves 8-dp fractional crypto quantity and normalizes $ to USD"
    [ "2024-03-10,TRANSFER,,1,6.1725,0.00,USD",
      "2024-03-10,BUY,BTC,0.00012345,50000.00000000,0.0000,USD"
    ]
    (Lib.rowToLineWithCurrency "$" Lib.OutputKapjiCgtCalc satoshiRow)

testCgtCalcSellAsProceeds :: TestTree
testCgtCalcSellAsProceeds = testCase "Correctly formats a Sell with cash transfer for cgt-calc" $ do
  let sellTxn :: Transaction
      sellTxn =
        t
          (fromGregorian 2023 2 15)
          "Stock sale"
          [ p "assets:broker:GOOG" (-5) "GOOG",
            p "assets:bank" 75 "GBP"
          ]
      journal = addTransaction sellTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"

  let opts = defaultOptions {Lib.commodities = [comm], Lib.targetCurrency = T.pack "GBP", Lib.outputFormat = Lib.OutputKapjiCgtCalc}
  let (_, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton comm 10, []) -- Start with some balance
          sellTxn

  output <- case rows of
    [row] -> return $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got" ++ show (length rows)

  -- 5 GOOG for £15 each. Total proceeds = 75.
  -- Cash transfer row should be -75
  let expectedOutput =
        T.unlines
          [ "2023-02-15,SELL,GOOG,5.000,15.00000000,0.0000,GBP",
            "2023-02-15,TRANSFER,,1,-75,0.00,GBP"
          ]
  assertEqual "cgt-calc Sell with cash transfer output format is correct" expectedOutput output

testSellTransaction :: TestTree
testSellTransaction = testCase "Correctly identifies a Sell and creates a TradeRow" $ do
  -- Mock Transaction for Sell (5 shares at $15.00 each)
  let sellTxn :: Transaction
      sellTxn =
        t
          (fromGregorian 2023 2 15)
          "Stock sale"
          [ p "assets:broker:GOOG" (-5) "GOOG",
            p "assets:bank" 75 "£"
          ]
      journal = addTransaction sellTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      initialBal = 10 -- Start with 10 shares
  let opts = defaultOptions {Lib.commodities = [comm]}
  let (finalBals, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton comm initialBal, [])
          sellTxn

  assertEqual "Final balance should be 5" 5 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Sell" Lib.Sell trType
      assertEqual "Quantity sold is 5" 5 trQty
      assertApproxEqual "Unit price is correct (15.00)" 15.00 trPrice 0.0001
      assertEqual "Total fees are correct" 0 trExpenses -- No fees in this transaction
      assertEqual "Total tax is correct" 0 trTax -- No explicit tax in sellTxn
      assertEqual "Balance is correct" 5 trBalance
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testSplitTransaction :: TestTree
testSplitTransaction = testCase "Correctly identifies a Split and creates a RestructuringRow" $ do
  -- Mock Transaction for Split (10 -> 20 shares, uses equity:splits)
  let splitTxn :: Transaction
      splitTxn =
        t
          (fromGregorian 2023 3 1)
          "2-for-1 Split"
          [ p "assets:broker:GOOG" 10 "GOOG", -- The difference
            p "equity:splits" (-10) "GOOG"
          ]
      journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      initialBal = 10 -- 10 shares before split
  let opts = defaultOptions {Lib.commodities = [comm]}
  let (finalBals, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton comm initialBal, [])
          splitTxn

  assertEqual "Final balance should be 20" 20 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [RestructuringRow {..}] -> do
      assertEqual "Old Qty is 10" 10 rrOldQty
      assertEqual "New Qty is 20" 20 rrNewQty
    _ -> assertFailure $ "Expected exactly one RestructuringRow, but got " ++ show (length rows)

testStampDutyTransaction :: TestTree
testStampDutyTransaction = testCase "Correctly identifies a Buy with Stamp Duty" $ do
  -- Mock Transaction for Buy with Stamp Duty (10 shares at $10.00 each + $0.25 stamp duty)
  let stampDutyTxn :: Transaction
      stampDutyTxn =
        t
          (fromGregorian 2023 4 1)
          "Stock purchase with stamp duty"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "expenses:fees" 5 "£",
            p "expenses:taxes" 0.25 "£",
            p "assets:bank" (-105.25) "£"
          ]
      journal = addTransaction stampDutyTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"

  let opts = defaultOptions {Lib.commodities = [comm]}
  let (finalBals, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.empty, [])
          stampDutyTxn

  assertEqual "Final balance should be 10" 10 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Buy" Lib.Buy trType
      assertEqual "Quantity is correct" 10 trQty
      assertApproxEqual "Unit price is correct (10)" 10 trPrice 0.0001
      assertEqual "Total fees are correct" 5 trExpenses
      assertEqual "Total tax is correct" 0.25 trTax
      assertEqual "Balance is correct" 10 trBalance
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testLedgerFileEnvVar :: TestTree
testLedgerFileEnvVar = testCase "Finds journal file from LEDGER_FILE env var and formats Buy correctly" $
  withSystemTempDirectory "test-env-var" $ \tmpDir -> do
    let journalPath = tmpDir </> "test.journal"
        journalContent =
          T.unlines
            [ "2025-01-15 buy goog",
              "  assets:broker:goog   1 GOOG @ £10",
              "  expenses:fees        £0.50",
              "  assets:cash          £-10.50"
            ]
    TIO.writeFile journalPath journalContent
    setEnv "LEDGER_FILE" journalPath
    let opts =
          defaultOptions
            { Lib.journalFile = Nothing,
              Lib.commodities = ["GOOG"],
              Lib.outputFormat = Lib.OutputWebCgtCalculator
            }
    (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
    output <- readIORef outputRef

    let expectedOutput =
          T.unlines
            [ "BUY\t15/01/2025\tGOOG\t1.0000\t10.00000000\t0.5000\t0.0000"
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
                "  expenses:fees        £2",
                "  assets:cash         £1998"
              ]
      TIO.writeFile journalPath journalContent
      -- Make sure LEDGER_FILE is not set, so it falls back to the default path
      unsetEnv "LEDGER_FILE"
      let opts =
            defaultOptions
              { Lib.journalFile = Nothing,
                Lib.commodities = ["MSFT"],
                Lib.outputFormat = Lib.OutputWebCgtCalculator
              }

      (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
      output <- readIORef outputRef

      assertEqual
        "Output should match expected cgtcalculator CSV format for a Sell"
        ( T.unlines
            [ "SELL\t20/02/2025\tMSFT\t10.0000\t200.00000000\t2.0000\t0.0000"
            ]
        )
        (T.unlines output)

testSplitTransactionOutput :: TestTree
testSplitTransactionOutput = testCase "Pre-rebases pre-split fractional trades and omits R rows for cgtcalculator.com" $ do
  let preSplitBuy =
        TradeRow
          (fromGregorian 2022 6 25)
          Lib.Buy
          "GOOG"
          1.553
          1843.25
          2862.56725
          0
          0
          1.553
          "Pre-split vest"
      split20 = RestructuringRow (fromGregorian 2022 7 18) "GOOG" 1.553 31.06
      postSplitSell =
        TradeRow
          (fromGregorian 2022 10 14)
          Lib.Sell
          "GOOG"
          31.06
          90
          2795.4
          0
          0
          0
          "Post-split sale"
      consolidation = RestructuringRow (fromGregorian 2023 3 1) "GOOG" 10 1
  -- Direct rowToLine omits RestructuringRow for OutputWebCgtCalculator
  assertEqual "RestructuringRow emits no R line" [] (Lib.rowToLine Lib.OutputWebCgtCalculator split20)
  -- Rebase across 20:1 split preserves exact fractional post-split shares (31.0600, not truncated 31)
  let rebased = Lib.rebaseSplits [preSplitBuy, split20, postSplitSell]
      formatted = concatMap (Lib.rowToLine Lib.OutputWebCgtCalculator) rebased
      expected =
        [ "BUY\t25/06/2022\tGOOG\t31.0600\t92.16250000\t0.0000\t0.0000",
          "SELL\t14/10/2022\tGOOG\t31.0600\t90.00000000\t0.0000\t0.0000"
        ]
  assertEqual "Pre-split fractional buy is rebased to 31.0600 post-split shares" expected formatted
  -- Sequential split (20:1) then consolidation (1:10) => net 2x factor, >4dp qty formatted cleanly
  let fineBuy = preSplitBuy {trQty = 1.11111, trGrossAmount = 222.222}
      seqFormatted =
        concatMap
          (Lib.rowToLine Lib.OutputWebCgtCalculator)
          (Lib.rebaseSplits [fineBuy, split20, consolidation])
  assertEqual
    "Sequential split + consolidation rebases with >4dp precision without trailing zeros"
    ["BUY\t25/06/2022\tGOOG\t2.22222\t100.00000000\t0.0000\t0.0000"]
    seqFormatted

testCgtCalcSplitOutput :: TestTree
testCgtCalcSplitOutput = testCase "Correctly formats a Split transaction for cgt-calc (uses quantity change)" $ do
  let initialBal = 100
      -- 2-for-1 Split (100 -> 200 shares)
      splitTxn :: Transaction
      splitTxn =
        t
          (fromGregorian 2023 3 1)
          "2-for-1 Split"
          [ p "assets:broker:GOOG" 100 "GOOG",
            p "equity:splits" (-100) "GOOG"
          ]
      commodity = "GOOG"
      journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal

  -- Manually process the transaction
  let opts = defaultOptions {Lib.commodities = [commodity], Lib.targetCurrency = T.pack "GBP", Lib.outputFormat = Lib.OutputKapjiCgtCalc}
  let (_, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton commodity initialBal, [])
          splitTxn

  output <- case rows of
    [row] -> return $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got" ++ show (length rows)
  -- Expected change = 200 - 100 = 100
  let expectedOutput = T.unlines ["2023-03-01,STOCK_SPLIT,GOOG,100.000000,0.00,0.00,GBP"]
  assertEqual "cgt-calc Split transaction output format is correct" expectedOutput output

testFxTransaction :: TestTree
testFxTransaction = testCase "Correctly converts currency for a sale" $ do
  let fxTxn =
        t
          (fromGregorian 2025 9 25)
          "Sell GOOG"
          [ p "assets:broker:GOOG" (-10) "GOOG",
            p "assets:broker:cash" 1000 "$"
          ]
      -- Journal with a price directive for $ to £ conversion
      journal =
        nulljournal
          { jtxns = [fxTxn],
            jpricedirectives = [price (fromGregorian 2025 9 25) "$" "£" 0.8]
          }
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      initialBal = 10 -- Assume 10 shares initially for a sell
  let opts = defaultOptions {Lib.commodities = [comm]}
  let (finalBals, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton comm initialBal, [])
          fxTxn

  assertEqual "Final balance should be 0" 0 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Sell" Lib.Sell trType
      assertEqual "Quantity sold is correct" 10 trQty
      assertApproxEqual "Unit price is correct (80.00)" 80.00 trPrice 0.0001
      -- \$1000 * £0.80/$ = £800. £800 / 10 shares = £80.00
      assertEqual "Total fees are correct" 0 trExpenses
      assertEqual "Total tax is correct" 0 trTax
      assertEqual "Balance is correct" 0 trBalance
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testVestTransaction :: TestTree
testVestTransaction = testCase "Correctly identifies a Vest transaction as a Buy" $ do
  let vestTxn =
        t
          (fromGregorian 2020 6 25)
          "Vest @ $1,431.97"
          [ p "assets:broker" 2.121 "GOOG",
            p "income" (-2.121) "GOOG"
          ]
      journal =
        nulljournal
          { jtxns = [vestTxn],
            jpricedirectives = [price (fromGregorian 2020 6 25) "GOOG" "£" 1150] -- Assume mkt price
          }
      oracle = journalPriceOracle True journal
      comm = T.pack "GOOG"

  let opts = defaultOptions {Lib.commodities = [comm]}
  let (finalBals, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.empty, [])
          vestTxn

  assertEqual "Final balance should be 2.121" 2.121 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Buy" Lib.Buy trType
      assertEqual "Quantity is correct" 2.121 trQty
      assertApproxEqual "Unit price is correct (market price)" 1150.0 trPrice 0.0001
      assertEqual "Total fees are correct" 0 trExpenses
      assertEqual "Total tax is correct" 0 trTax
      assertEqual "Balance is correct" 2.121 trBalance
      assertEqual "Preserves transaction description on vest" "Vest @ $1,431.97" trNotes
    _ -> assertFailure $ "Expected exactly one TradeRow for Vest, but got " ++ show (length rows)

  -- Also verify capitalized Income:GSU account matching and multi-tranche @ cost summing
  jMulti <-
    readJournal'' $
      T.unlines
        [ "P 2024-06-25 GOOG £140",
          "",
          "2024-06-25 Capitalized Income:GSU vest",
          "  assets:broker      2 GOOG",
          "  Income:GSU        -2 GOOG",
          "",
          "2024-07-25 Multi-tranche priced vest",
          "  assets:broker      2 GOOG @ £150",
          "  assets:broker      3 GOOG @ £150",
          "  Income:GSU"
        ]
  case Lib.extractJournalRows (defaultOptions {Lib.commodities = ["GOOG"]}) jMulti of
    [r1@TradeRow {}, r2@TradeRow {}] -> do
      assertEqual "Capitalized Income:GSU uses P market price (£280)" 280 (trGrossAmount r1)
      assertEqual "Multi-tranche @ postings sum explicit costs (£750)" 750 (trGrossAmount r2)
    other -> assertFailure $ "Expected 2 TradeRows, got " ++ show (length other)

testSaleWithTotalCost :: TestTree
testSaleWithTotalCost = testCase "Correctly processes a Sale with '@@' total cost" $ do
  let saleTxn =
        t
          (fromGregorian 2020 8 3)
          "Sale @ $1,470"
          [ (p "assets:broker" (-5.121) "GOOG")
              { pamount =
                  mixedAmount
                    (a "GOOG" (-5.121))
                      { acost = Just $ TotalCost (a "$" 7527.87)
                      }
              },
            p "assets:broker" 7527.71 "$",
            p "expenses:fees:SEC" 0.16 "$"
          ]

      journal =
        nulljournal
          { jtxns = [saleTxn],
            jpricedirectives = [price (fromGregorian 2020 8 3) "$" "£" 0.8] -- Assume exchange rate
          }
      oracle = journalPriceOracle True journal
      comm = T.pack "GOOG"
      initialBal = 10

  let opts = defaultOptions {Lib.commodities = [comm]}
  let (finalBals, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton comm initialBal, [])
          saleTxn

  assertEqual "Final balance should be 4.879" 4.879 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {..}] -> do
      assertEqual "Transaction type is Sell" Lib.Sell trType
      assertEqual "Quantity is correct" 5.121 trQty
      -- Proceeds: $7527.87 * 0.8 = £6022.296. Price: 6022.296 / 5.121 = 1176.0
      assertApproxEqual "Unit price is correct" 1176.0 trPrice 0.01
      -- Fees: $0.16 * 0.8 = £0.128
      assertApproxEqual "Total fees are correct" 0.128 trExpenses 0.0001
      assertEqual "Total tax is correct" 0 trTax
      assertEqual "Balance is correct" 4.879 trBalance
    _ -> assertFailure $ "Expected exactly one TradeRow for Sale, but got " ++ show (length rows)

testNegativePriceSale :: TestTree
testNegativePriceSale = testCase "Correctly calculates positive price for Sale with @@ total cost" $ do
  let saleTxn =
        t
          (fromGregorian 2025 11 28)
          "Sale"
          [ p "assets:broker:MSSB" 6939.91 "$",
            (p "assets:broker:MSSB" (-21.326) "GOOG")
              { pamount =
                  mixedAmount
                    (a "GOOG" (-21.326))
                      { acost = Just $ TotalCost (a "$" (-6939.91))
                      }
              }
          ]
      journal =
        nulljournal
          { jtxns = [saleTxn],
            jpricedirectives = [price (fromGregorian 2025 11 28) "$" "£" 0.8]
          }
      oracle = journalPriceOracle True journal
      opts = defaultOptions {Lib.commodities = ["GOOG"]}
      (_, rows) = Lib.processTxn oracle opts (Map.singleton "GOOG" 21.326, []) saleTxn
      linesOut = concatMap (Lib.rowToLine Lib.OutputWebCgtCalculator) rows

  -- We expect the price to be positive.
  -- Calculation:
  -- Total Value = $6,939.91 * 0.8 = £5551.928
  -- Quantity = 21.326
  -- Price = 5551.928 / 21.326 = 260.3361
  -- The output CSV line format: Type,Date,Company,Shares,Price,Charges,Tax
  -- SELL,28/11/2025,GOOG,21.3260,260.3361,0.0000,0.0000

  let sellLine = find (T.isPrefixOf "SELL") linesOut
  case sellLine of
    Nothing -> assertFailure $ "Could not find SELL line in output:\n" ++ T.unpack (T.unlines linesOut)
    Just line -> do
      let parts = T.splitOn "\t" line
          priceStr = parts !! 4
          priceVal = read (T.unpack priceStr) :: Double
      assertBool "Price should be positive" (priceVal > 0)
      assertApproxEqual "Price should be correct" 260.3361 priceVal 0.0001

testDebugOutput :: TestTree
testDebugOutput = testCase "Debug output shows internal representation" $ do
  let opts = defaultOptions {Lib.outputFormat = Lib.OutputDebug, Lib.commodities = ["GOOG"]}
      txn =
        t
          (fromGregorian 2025 1 15)
          "Buy"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "assets:cash" (-100) "GBP"
          ]
      journal = addTransaction txn nulljournal
      oracle = journalPriceOracle False journal
      (_, rows) = Lib.processTxn oracle opts (Map.empty, []) txn
      outputStr = T.unlines $ concatMap (Lib.rowToLine Lib.OutputDebug) rows

  -- Check if output contains "TradeRow" (Show instance)
  assertBool "Output should contain TradeRow representation" (T.isInfixOf "TradeRow" outputStr)
  assertBool "Output should contain balance field" (T.isInfixOf "trBalance =" outputStr)

testGallowayCgtCalcBuy :: TestTree
testGallowayCgtCalcBuy = testCase "Correctly formats a Buy for mattjgalloway cgtcalc" $ do
  let buyTxn :: Transaction
      buyTxn =
        t
          (fromGregorian 2023 1 10)
          "Stock purchase"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "expenses:fees" 5 "GBP",
            p "assets:bank" (-105) "GBP"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
  let opts =
        defaultOptions
          { Lib.commodities = [comm],
            Lib.targetCurrency = T.pack "GBP",
            Lib.outputFormat = Lib.OutputGallowayCgtCalc
          }

  let (_, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.empty, [])
          buyTxn

  output <- case rows of
    [row] -> return $ T.unlines $ Lib.rowToLine Lib.OutputGallowayCgtCalc row
    _ -> assertFailure $ "expected one row, but got" ++ show (length rows)
  let expectedOutput = T.unlines ["BUY 10/01/2023 GOOG 10.0000 10.00000000 5.0000"]
  assertEqual "cgtcalc Buy output format is correct" expectedOutput output

testGallowayCgtCalcSell :: TestTree
testGallowayCgtCalcSell = testCase "Correctly formats a Sell for mattjgalloway cgtcalc" $ do
  let sellTxn :: Transaction
      sellTxn =
        t
          (fromGregorian 2023 2 15)
          "Stock sale"
          [ p "assets:broker:GOOG" (-5) "GOOG",
            p "assets:bank" 75 "GBP"
          ]
      journal = addTransaction sellTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = T.pack "GOOG"
      initialBal = 10
  let opts =
        defaultOptions
          { Lib.commodities = [comm],
            Lib.targetCurrency = T.pack "GBP",
            Lib.outputFormat = Lib.OutputGallowayCgtCalc
          }

  let (_, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton comm initialBal, [])
          sellTxn

  output <- case rows of
    [row] -> return $ T.unlines $ Lib.rowToLine Lib.OutputGallowayCgtCalc row
    _ -> assertFailure $ "expected one row, but got" ++ show (length rows)
  let expectedOutput = T.unlines ["SELL 15/02/2023 GOOG 5.0000 15.00000000 0.0000"]
  assertEqual "cgtcalc Sell output format is correct" expectedOutput output

testGallowayCgtCalcSplit :: TestTree
testGallowayCgtCalcSplit = testCase "Correctly formats a Split for mattjgalloway cgtcalc" $ do
  let initialBal = 100
      splitTxn :: Transaction
      splitTxn =
        t
          (fromGregorian 2023 3 1)
          "2-for-1 Split"
          [ p "assets:broker:GOOG" 100 "GOOG",
            p "equity:splits" (-100) "GOOG"
          ]
      commodity = "GOOG"
      journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal

  let opts =
        defaultOptions
          { Lib.commodities = [commodity],
            Lib.targetCurrency = T.pack "GBP",
            Lib.outputFormat = Lib.OutputGallowayCgtCalc
          }
  let (_, rows) =
        Lib.processTxn
          oracle
          opts
          (Map.singleton commodity initialBal, [])
          splitTxn

  output <- case rows of
    [row] -> return $ T.unlines $ Lib.rowToLine Lib.OutputGallowayCgtCalc row
    _ -> assertFailure $ "expected one row, but got" ++ show (length rows)
  let expectedOutput = T.unlines ["SPLIT 01/03/2023 GOOG 2.000000"]
  assertEqual "cgtcalc Split output format is correct" expectedOutput output

testQuantityFormatting :: TestTree
testQuantityFormatting =
  testGroup
    "Quantity printf formatting"
    [ testCase "Normal value" $
        assertEqual
          "Formats normal values correctly"
          "123.4567"
          (printf "%.4f" (123.4567 :: Quantity) :: String),
      testCase "Very small value" $
        assertEqual
          "Formats small values without loss"
          "0.00000001"
          (printf "%.8f" (0.00000001 :: Quantity) :: String),
      testCase "Very large value" $
        assertEqual
          "Formats large values correctly"
          "123456789.0123"
          (printf "%.4f" (123456789.0123 :: Quantity) :: String),
      testCase "Many decimal places" $
        assertEqual
          "Formats many decimal places"
          "0.12345678"
          (printf "%.8f" (0.12345678 :: Quantity) :: String),
      testCase "Extreme decimal places (precision loss check)" $
        -- Double precision is ~15-17 decimal digits. 20 digits should NOT show loss now.
        assertEqual
          "Formats 20 decimal places (no loss expected)"
          "0.12345678901234567890"
          (printf "%.20f" (0.12345678901234567890 :: Quantity) :: String),
      testCase "No precision specified" $
        assertEqual
          "Uses inherent precision when none specified"
          "123.456" -- 123.456 :: Quantity has 3 decimal places
          (printf "%f" (123.456 :: Quantity) :: String),
      testCase "Exponential format (%e)" $
        assertEqual
          "Formats with %e"
          "1.23456e2"
          (printf "%e" (123.456 :: Quantity) :: String),
      testCase "Uppercase exponential format (%E) with precision" $
        assertEqual
          "Formats with %.2E"
          "1.23E2"
          (printf "%.2E" (123.456 :: Quantity) :: String),
      testCase "Exponential format for small value" $
        assertEqual
          "Formats small value with %.3e"
          "1.250e-4"
          (printf "%.3e" (0.000125 :: Quantity) :: String),
      testCase "Exponential format for negative value with modifiers" $
        assertEqual
          "Formats negative value with %+012.2e"
          "-000001.23e2"
          (printf "%+012.2e" ((-123.456) :: Quantity) :: String),
      testCase "Exponential format extreme decimal places (precision loss check)" $
        assertEqual
          "Formats 20 decimal places in exponential format without precision loss"
          "1.23456789012345678901e-1"
          (printf "%.20e" (0.123456789012345678901 :: Quantity) :: String),
      testCase "Exponential format rounding rollover (9.99 -> 1.0e1)" $
        assertEqual
          "Handles rounding rollover to next power of 10"
          "1.0e1"
          (printf "%.1e" (9.99 :: Quantity) :: String),
      testCase "Exponential format zero" $
        assertEqual
          "Formats zero in exponential format"
          "0.00e0"
          (printf "%.2e" (0 :: Quantity) :: String)
    ]

testQuantityModifiers :: TestTree
testQuantityModifiers =
  testGroup
    "Quantity printf modifiers"
    [ testCase "Zero padding and sign" $
        assertEqual
          "Formats with %+010.2f"
          "+000123.46" -- 123.456 rounded to 2 places is 123.46
          (printf "%+010.2f" (123.456 :: Quantity) :: String),
      testCase "Negative with zero padding" $
        assertEqual
          "Formats negative with %010.2f"
          "-000123.46"
          (printf "%010.2f" ((-123.456) :: Quantity) :: String),
      testCase "Left adjustment" $
        assertEqual
          "Formats with %-10.2f"
          "123.46    "
          (printf "%-10.2f" (123.456 :: Quantity) :: String),
      testCase "Space sign" $
        assertEqual
          "Formats with % .2f"
          " 123.46"
          (printf "% .2f" (123.456 :: Quantity) :: String)
    ]

testHmrcFixtureOutput :: TestTree
testHmrcFixtureOutput =
  testGroup
    "HMRC fixture output"
    [ testGroup
        "CG51590 Example 1 (Ms Davy)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-cg51590-example1.journal",
                      Lib.commodities = ["ACME"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 15/04/2020 ACME 1000.0000 1.30000000 0.0000",
                "BUY 04/08/2020 ACME 1000.0000 1.45000000 0.0000",
                "BUY 19/01/2021 ACME 500.0000 1.90000000 0.0000",
                "SELL 16/03/2022 ACME 2000.0000 3.42500000 0.0000",
                "BUY 07/04/2022 ACME 2000.0000 3.39500000 0.0000",
                "SELL 10/12/2022 ACME 2200.0000 3.50000000 0.0000"
              ]
              output,
          testCase "cgt-calc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-cg51590-example1.journal",
                      Lib.commodities = ["ACME"],
                      Lib.outputFormat = Lib.OutputKapjiCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgt-calc output matches"
              [ "Date,Action,Symbol,Quantity,Price,Fees,Currency",
                "2020-04-15,TRANSFER,,1,1300,0.00,GBP",
                "2020-04-15,BUY,ACME,1000.000,1.30000000,0.0000,GBP",
                "2020-08-04,TRANSFER,,1,1450,0.00,GBP",
                "2020-08-04,BUY,ACME,1000.000,1.45000000,0.0000,GBP",
                "2021-01-19,TRANSFER,,1,950,0.00,GBP",
                "2021-01-19,BUY,ACME,500.000,1.90000000,0.0000,GBP",
                "2022-03-16,SELL,ACME,2000.000,3.42500000,0.0000,GBP",
                "2022-03-16,TRANSFER,,1,-6850,0.00,GBP",
                "2022-04-07,TRANSFER,,1,6790,0.00,GBP",
                "2022-04-07,BUY,ACME,2000.000,3.39500000,0.0000,GBP",
                "2022-12-10,SELL,ACME,2200.000,3.50000000,0.0000,GBP",
                "2022-12-10,TRANSFER,,1,-7700,0.00,GBP"
              ]
              output
        ],
      testGroup
        "CG51590 Example 2 (Mr Browne)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-cg51590-example2.journal",
                      Lib.commodities = ["BROWNE"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 17/08/2020 BROWNE 10000.0000 0.25000000 0.0000",
                "BUY 01/04/2021 BROWNE 10000.0000 0.26000000 0.0000",
                "BUY 08/10/2021 BROWNE 4000.0000 0.26500000 0.0000",
                "SELL 10/12/2022 BROWNE 7500.0000 0.40000000 0.0000"
              ]
              output
        ],
      testGroup
        "CG51590 Example 3 (Mrs Mountain)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-cg51590-example3.journal",
                      Lib.commodities = ["MOUNTAIN"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 27/05/2019 MOUNTAIN 7500.0000 2.80000000 0.0000",
                "BUY 06/02/2020 MOUNTAIN 4000.0000 4.12500000 0.0000",
                "BUY 28/07/2020 MOUNTAIN 4000.0000 4.25000000 0.0000",
                "BUY 31/03/2021 MOUNTAIN 6000.0000 4.83333333 0.0000",
                "SELL 13/06/2022 MOUNTAIN 16500.0000 6.95000000 0.0000"
              ]
              output
        ],
      testGroup
        "CG51590 Example 4 (The Peninsula Trust)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-cg51590-example4.journal",
                      Lib.commodities = ["PENINSULA"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 24/09/2019 PENINSULA 15000.0000 0.45000000 0.0000",
                "BUY 30/01/2020 PENINSULA 9000.0000 0.40000000 0.0000",
                "BUY 14/06/2020 PENINSULA 12000.0000 1.15000000 0.0000",
                "BUY 26/11/2021 PENINSULA 9000.0000 1.05000000 0.0000",
                "SELL 23/02/2022 PENINSULA 20000.0000 1.95000000 0.0000"
              ]
              output
        ],
      testGroup
        "HS284 Example 2 (Mr Schneider / Mesopotamia plc)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-hs284-example2.journal",
                      Lib.commodities = ["MESO"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2020 MESO 9500.0000 1.00000000 0.0000",
                "SELL 30/08/2021 MESO 4000.0000 1.50000000 0.0000",
                "BUY 11/09/2021 MESO 500.0000 1.70000000 0.0000"
              ]
              output
        ],
      testGroup
        "HS284 Example 3 (Ms Pierson / Lobster plc)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-hs284-example3.journal",
                      Lib.commodities = ["LOBSTER"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 15/04/2018 LOBSTER 1000.0000 4.00000000 150.0000",
                "BUY 10/09/2019 LOBSTER 500.0000 4.10000000 80.0000",
                "SELL 20/05/2021 LOBSTER 700.0000 4.80000000 100.0000",
                "SELL 15/02/2023 LOBSTER 400.0000 5.20000000 105.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22251 (Victoria)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22251.journal",
                      Lib.commodities = ["TOKENA"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKENA 100.0000 10.00000000 0.0000",
                "BUY 18/09/2021 TOKENA 50.0000 2500.00000000 0.0000",
                "SELL 01/12/2021 TOKENA 50.0000 6000.00000000 0.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22252 (Martyn)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22252.journal",
                      Lib.commodities = ["TOKENB"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKENB 5000.0000 0.10000000 0.0000",
                "SELL 23/06/2021 TOKENB 1000.0000 0.80000000 0.0000",
                "BUY 23/06/2021 TOKENB 1600.0000 0.62500000 0.0000",
                "SELL 23/06/2021 TOKENB 500.0000 1.20000000 0.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22253 (Rachel)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22253.journal",
                      Lib.commodities = ["TOKENC"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKENC 2000.0000 0.50000000 0.0000",
                "SELL 31/03/2021 TOKENC 1000.0000 0.40000000 0.0000",
                "SELL 20/04/2021 TOKENC 500.0000 0.30000000 0.0000",
                "BUY 21/04/2021 TOKENC 700.0000 0.25000000 0.0000",
                "BUY 28/04/2021 TOKENC 500.0000 0.20000000 0.0000",
                "BUY 01/05/2021 TOKENC 500.0000 0.30000000 0.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22254 (Daniel)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22254.journal",
                      Lib.commodities = ["TOKEND"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKEND 8000.0000 0.12500000 0.0000",
                "SELL 31/01/2021 TOKEND 5000.0000 0.10000000 0.0000",
                "BUY 31/01/2021 TOKEND 4000.0000 0.08000000 0.0000",
                "BUY 31/01/2021 TOKEND 1000.0000 0.07500000 0.0000",
                "BUY 31/01/2021 TOKEND 1000.0000 0.07000000 0.0000",
                "SELL 31/01/2021 TOKEND 2000.0000 0.07100000 0.0000",
                "BUY 31/01/2021 TOKEND 500.0000 0.07000000 0.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22255 (Melanie)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22255.journal",
                      Lib.commodities = ["TOKENE"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKENE 14000.0000 14.28571429 0.0000",
                "SELL 30/08/2021 TOKENE 4000.0000 40.00000000 0.0000",
                "BUY 11/09/2021 TOKENE 500.0000 35.00000000 0.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22256 (Gulferaz)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22256.journal",
                      Lib.commodities = ["TOKENF"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKENF 100000.0000 3.00000000 0.0000",
                "BUY 31/07/2021 TOKENF 10000.0000 4.50000000 0.0000",
                "SELL 31/07/2021 TOKENF 30000.0000 5.00000000 0.0000",
                "SELL 05/08/2021 TOKENF 20000.0000 5.00000000 0.0000",
                "BUY 06/08/2021 TOKENF 50000.0000 4.50000000 0.0000",
                "SELL 07/08/2021 TOKENF 100000.0000 1.50000000 0.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22257 (Elina)"
        [ testCase "TOKENG cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22257.journal",
                      Lib.commodities = ["TOKENG"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKENG 100000.0000 3.00000000 0.0000",
                "SELL 31/08/2021 TOKENG 1000.0000 3.20000000 0.0000",
                "BUY 31/08/2021 TOKENG 600.0000 2.83333333 0.0000",
                "SELL 31/08/2021 TOKENG 550.0000 3.00000000 0.0000",
                "BUY 04/09/2021 TOKENG 180.0000 3.11111111 0.0000",
                "SELL 16/09/2021 TOKENG 400.0000 2.70000000 0.0000",
                "BUY 27/10/2021 TOKENG 900.0000 2.66666667 0.0000"
              ]
              output,
          testCase "TOKENH cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22257.journal",
                      Lib.commodities = ["TOKENH"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 31/08/2021 TOKENH 10000.0000 0.32000000 0.0000",
                "SELL 31/08/2021 TOKENH 5000.0000 0.38400000 0.0000",
                "BUY 31/08/2021 TOKENH 5000.0000 0.35200000 0.0000",
                "SELL 04/09/2021 TOKENH 2000.0000 0.27900000 0.0000",
                "BUY 16/09/2021 TOKENH 4000.0000 0.27000000 0.0000",
                "SELL 27/10/2021 TOKENH 12000.0000 0.20250000 0.0000"
              ]
              output
        ],
      testGroup
        "CRYPTO22280 (Terri)"
        [ testCase "cgtcalc format" $ do
            let opts =
                  defaultOptions
                    { Lib.journalFile = Just "test/fixtures/hmrc-crypto22280.journal",
                      Lib.commodities = ["TOKEN"],
                      Lib.outputFormat = Lib.OutputGallowayCgtCalc
                    }
            (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
            output <- readIORef outputRef
            assertEqual
              "cgtcalc output matches"
              [ "BUY 01/01/2021 TOKEN 10000.0000 2.00000000 0.0000",
                "SELL 01/08/2021 TOKEN 1001.0000 5.00000000 5.0000"
              ]
              output
        ]
    ]

testCalcCoreTypes :: TestTree
testCalcCoreTypes =
  testGroup
    "UK CGT core domain types & tax year helpers"
    [ testCase "5 April belongs to ending tax year; 6 April starts new tax year" $ do
        assertEqual "2021-04-05 is 2020/21" (Calc.TaxYear 2020) (Calc.taxYearOf (fromGregorian 2021 4 5))
        assertEqual "2021-04-06 is 2021/22" (Calc.TaxYear 2021) (Calc.taxYearOf (fromGregorian 2021 4 6))
        assertEqual "2022-01-15 is 2021/22" (Calc.TaxYear 2021) (Calc.taxYearOf (fromGregorian 2022 1 15))
        assertEqual "2022-04-05 is 2021/22" (Calc.TaxYear 2021) (Calc.taxYearOf (fromGregorian 2022 4 5))
        assertEqual "2022-04-06 is 2022/23" (Calc.TaxYear 2022) (Calc.taxYearOf (fromGregorian 2022 4 6)),
      testCase "taxYearStart and taxYearEnd return 6 April and 5 April" $ do
        assertEqual "Start of 2025/26" (fromGregorian 2025 4 6) (Calc.taxYearStart (Calc.TaxYear 2025))
        assertEqual "End of 2025/26" (fromGregorian 2026 4 5) (Calc.taxYearEnd (Calc.TaxYear 2025)),
      testCase "formatTaxYear formats standard and century-boundary years" $ do
        assertEqual "2008/09" "2008/09" (Calc.formatTaxYear (Calc.TaxYear 2008))
        assertEqual "2021/22" "2021/22" (Calc.formatTaxYear (Calc.TaxYear 2021))
        assertEqual "1999/2000" "1999/2000" (Calc.formatTaxYear (Calc.TaxYear 1999)),
      testCase "annualExemptAmount covers 2008/09..2026/27 and returns Nothing outside range" $ do
        assertEqual "Pre-2008 is Nothing" Nothing (Calc.annualExemptAmount (Calc.TaxYear 2007))
        assertEqual "2008/09 is £9,600" (Just 9600) (Calc.annualExemptAmount (Calc.TaxYear 2008))
        assertEqual "2022/23 is £12,300" (Just 12300) (Calc.annualExemptAmount (Calc.TaxYear 2022))
        assertEqual "2023/24 is £6,000" (Just 6000) (Calc.annualExemptAmount (Calc.TaxYear 2023))
        assertEqual "2024/25 is £3,000" (Just 3000) (Calc.annualExemptAmount (Calc.TaxYear 2024))
        assertEqual "2026/27 is £3,000" (Just 3000) (Calc.annualExemptAmount (Calc.TaxYear 2026))
        assertEqual "Unlegislated future year is Nothing" Nothing (Calc.annualExemptAmount (Calc.TaxYear 2027)),
      testCase "buildTaxYearSummary aggregates gains, losses, AEA, and taxable gain" $ do
        let dGain =
              Calc.MatchedDisposal
                { Calc.mdDate = fromGregorian 2024 6 1,
                  Calc.mdCommodity = "GOOG",
                  Calc.mdQty = 100,
                  Calc.mdGrossProceeds = 10050,
                  Calc.mdDisposalCosts = 50,
                  Calc.mdMatches = [Calc.MatchPiece Calc.Section104 100 2000],
                  Calc.mdPoolAfter = Calc.S104Pool 50 1000
                }
            dLoss =
              Calc.MatchedDisposal
                { Calc.mdDate = fromGregorian 2024 9 1,
                  Calc.mdCommodity = "GOOG",
                  Calc.mdQty = 50,
                  Calc.mdGrossProceeds = 500,
                  Calc.mdDisposalCosts = 0,
                  Calc.mdMatches = [Calc.MatchPiece Calc.Section104 50 1500],
                  Calc.mdPoolAfter = Calc.emptyPool
                }
            summary = Calc.buildTaxYearSummary (Calc.TaxYear 2024) [dGain, dLoss] Calc.emptyPool
        -- dGain: proceeds 10050 - allowable cost (2000 + 50) = +8000
        -- dLoss: proceeds 500 - allowable cost 1500 = -1000
        assertEqual "Disposal count" 2 (Calc.tysDisposalCount summary)
        assertEqual "Gross proceeds" 10550 (Calc.tysGrossProceeds summary)
        assertEqual "Allowable costs" 3550 (Calc.tysAllowableCosts summary)
        assertEqual "Total gains" 8000 (Calc.tysTotalGains summary)
        assertEqual "Total losses" 1000 (Calc.tysTotalLosses summary)
        assertEqual "Net gain" 7000 (Calc.tysNetGain summary)
        assertEqual "AEA for 2024/25" (Just 3000) (Calc.tysAnnualExemptAmount summary)
        assertEqual "Taxable gain after £3,000 AEA" (Just 4000) (Calc.tysTaxableGainSingleCommodity summary)

        -- Also check flooring at 0 when net gain < AEA or net loss
        let summaryBelowAea = Calc.buildTaxYearSummary (Calc.TaxYear 2022) [dGain, dLoss] Calc.emptyPool
        assertEqual "Net gain £7,000 vs £12,300 AEA -> £0 taxable" (Just 0) (Calc.tysTaxableGainSingleCommodity summaryBelowAea)
        let summaryNetLoss = Calc.buildTaxYearSummary (Calc.TaxYear 2024) [dLoss] Calc.emptyPool
        assertEqual "Net loss -£1,000 -> £0 taxable" (Just 0) (Calc.tysTaxableGainSingleCommodity summaryNetLoss)
    ]

calcFixture :: FilePath -> Text -> IO Calc.CgtReport
calcFixture path comm = do
  let opts = defaultOptions {Lib.commodities = [comm]}
  rowsRes <- Lib.readJournalRows path opts
  rows <- either assertFailure return rowsRes
  either (assertFailure . Calc.formatCalcError) return (Calc.calculateCgt rows)

mkTradeRow :: Day -> Lib.TradeType -> Text -> Quantity -> Quantity -> Quantity -> CgtRow
mkTradeRow d ty comm qty gross fees =
  TradeRow
    { trDate = d,
      trType = ty,
      trCommodity = comm,
      trQty = qty,
      trPrice = if qty /= 0 then gross / qty else 0,
      trGrossAmount = gross,
      trExpenses = fees,
      trTax = 0,
      trBalance = 0,
      trNotes = ""
    }

testCalcS104Pool :: TestTree
testCalcS104Pool =
  testGroup
    "Section 104 pooling & corporate restructurings"
    [ testCase "HMRC CG51590 Example 2 (Mr Browne - rights issue)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example2.journal" "BROWNE"
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Tax year is 2022/23" (Calc.TaxYear 2022) (Calc.tysTaxYear tys)
            assertEqual "Allowable costs £1,925" 1925 (Calc.tysAllowableCosts tys)
            assertEqual "Net gain £1,075" 1075 (Calc.tysNetGain tys)
            assertEqual "Closing pool (16500, 4235)" (Calc.S104Pool 16500 4235) (Calc.tysClosingPool tys)
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CG51590 Example 3 (Mrs Mountain - exact repeating-decimal S104)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example3.journal" "MOUNTAIN"
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Exact allowable cost 2755500/43" (2755500 / 43) (Calc.tysAllowableCosts tys)
            assertEqual "Penny-rounded allowable cost £64,081.40" 64081.40 (Calc.roundToPence (Calc.tysAllowableCosts tys))
            assertEqual "Exact gain 2175525/43" (2175525 / 43) (Calc.tysNetGain tys)
            assertEqual "Penny-rounded gain £50,593.60" 50593.60 (Calc.roundToPence (Calc.tysNetGain tys))
            assertEqual "Remaining pool qty 5000" 5000 (Calc.poolQty (Calc.crFinalPool report))
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CG51590 Example 4 (The Peninsula Trust - two rights issues)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example4.journal" "PENINSULA"
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Exact allowable cost 44800/3" (44800 / 3) (Calc.tysAllowableCosts tys)
            assertEqual "Penny-rounded allowable cost £14,933.33" 14933.33 (Calc.roundToPence (Calc.tysAllowableCosts tys))
            assertEqual "Exact gain 72200/3" (72200 / 3) (Calc.tysNetGain tys)
            assertEqual "Penny-rounded gain £24,066.67" 24066.67 (Calc.roundToPence (Calc.tysNetGain tys))
            assertEqual "Closing pool (25000, 56000/3)" (Calc.S104Pool 25000 (56000 / 3)) (Calc.crFinalPool report)
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC HS284 Example 3 (Ms Pierson / Lobster plc - dealing fees across two tax years)" $ do
        report <- calcFixture "test/fixtures/hmrc-hs284-example3.journal" "LOBSTER"
        case Calc.crTaxYears report of
          [tys1, tys2] -> do
            assertEqual "Year 1 is 2021/22" (Calc.TaxYear 2021) (Calc.tysTaxYear tys1)
            assertEqual "Year 1 allowable cost £3,030.67" 3030.67 (Calc.roundToPence (Calc.tysAllowableCosts tys1))
            assertEqual "Year 1 gain £329.33" 329.33 (Calc.roundToPence (Calc.tysNetGain tys1))
            assertEqual "Year 1 closing pool (800, 10048/3)" (Calc.S104Pool 800 (10048 / 3)) (Calc.tysClosingPool tys1)

            assertEqual "Year 2 is 2022/23" (Calc.TaxYear 2022) (Calc.tysTaxYear tys2)
            assertEqual "Year 2 allowable cost £1,779.67" 1779.67 (Calc.roundToPence (Calc.tysAllowableCosts tys2))
            assertEqual "Year 2 gain £300.33" 300.33 (Calc.roundToPence (Calc.tysNetGain tys2))
            assertEqual "Year 2 closing pool (400, 5024/3)" (Calc.S104Pool 400 (5024 / 3)) (Calc.tysClosingPool tys2)
          other -> assertFailure $ "Expected 2 tax year summaries, got " ++ show (length other),
      testCase "HMRC CRYPTO22251 (Victoria - basic S104 disposal exceeding AEA)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22251.journal" "TOKENA"
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Allowable costs £42,000" 42000 (Calc.tysAllowableCosts tys)
            assertEqual "Net gain £258,000" 258000 (Calc.tysNetGain tys)
            assertEqual "Taxable gain after £12,300 AEA is £245,700" (Just 245700) (Calc.tysTaxableGainSingleCommodity tys)
            assertEqual "Final pool (100, 84000)" (Calc.S104Pool 100 84000) (Calc.crFinalPool report)
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CRYPTO22280 (Terri - fees satisfied in tokens)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22280.journal" "TOKEN"
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Gross proceeds £5,005" 5005 (Calc.tysGrossProceeds tys)
            assertEqual "Allowable costs £2,007" 2007 (Calc.tysAllowableCosts tys)
            assertEqual "Net gain £2,998" 2998 (Calc.tysNetGain tys)
            assertEqual "Final pool (8999, 17998)" (Calc.S104Pool 8999 17998) (Calc.crFinalPool report)
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "2-for-1 stock split scales S104 pool quantity while preserving pool cost" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "GSK" 100 1000 0,
                RestructuringRow (fromGregorian 2023 3 1) "GSK" 100 200,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "GSK" 50 400 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool is (150, 750)" (Calc.S104Pool 150 750) (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys] -> do
                assertEqual "Allowable cost £250" 250 (Calc.tysAllowableCosts tys)
                assertEqual "Gain £150" 150 (Calc.tysNetGain tys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "1-for-10 consolidation reduces S104 pool quantity while preserving pool cost" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "TSCO" 100 1000 0,
                RestructuringRow (fromGregorian 2023 3 1) "TSCO" 100 10,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "TSCO" 4 500 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool is (6, 600)" (Calc.S104Pool 6 600) (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys] -> do
                assertEqual "Allowable cost £400" 400 (Calc.tysAllowableCosts tys)
                assertEqual "Gain £100" 100 (Calc.tysNetGain tys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Full S104 pool depletion resets cleanly before starting a fresh pool" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 5 1) Lib.Buy "GOOG" 100 1000 0,
                mkTradeRow (fromGregorian 2023 9 1) Lib.Sell "GOOG" 100 1500 0,
                mkTradeRow (fromGregorian 2024 6 1) Lib.Buy "GOOG" 50 2000 0,
                mkTradeRow (fromGregorian 2024 9 1) Lib.Sell "GOOG" 25 1200 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool is (25, 1000)" (Calc.S104Pool 25 1000) (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys1, tys2] -> do
                assertEqual "Year 1 closing pool is empty" Calc.emptyPool (Calc.tysClosingPool tys1)
                assertEqual "Year 1 gain £500" 500 (Calc.tysNetGain tys1)
                assertEqual "Year 2 gain £200" 200 (Calc.tysNetGain tys2)
              other -> assertFailure $ "Expected 2 tax years, got " ++ show (length other),
      testCase "Selling more shares than held returns InsufficientShares error" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 5 1) Lib.Buy "GOOG" 50 500 0,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "GOOG" 60 720 0
              ]
        assertEqual
          "Returns InsufficientShares"
          ( Left
              Calc.InsufficientShares
                { Calc.errDate = fromGregorian 2023 6 1,
                  Calc.errCommodity = "GOOG",
                  Calc.errUnmatchedQty = 60,
                  Calc.errPoolAvailable = 50
                }
          )
          (Calc.calculateCgt rows),
      testCase "Restructuring on an empty S104 pool returns InvalidRestructuring error" $ do
        let rows = [RestructuringRow (fromGregorian 2023 3 1) "GOOG" 100 200]
        assertEqual
          "Returns InvalidRestructuring"
          ( Left
              Calc.InvalidRestructuring
                { Calc.errDate = fromGregorian 2023 3 1,
                  Calc.errCommodity = "GOOG",
                  Calc.errOldQty = 100,
                  Calc.errNewQty = 200,
                  Calc.errPoolQty = 0
                }
          )
          (Calc.calculateCgt rows)
    ]

testCalcSameDay :: TestTree
testCalcSameDay =
  testGroup
    "Same-day aggregation & matching (s.105)"
    [ testCase "HMRC CRYPTO22252 (Martyn - same-day match with excess buy entering S104 pool)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22252.journal" "TOKENB"
        assertEqual "Final S104 pool is (5100, 562.50)" (Calc.S104Pool 5100 (1125 / 2)) (Calc.crFinalPool report)
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Tax year is 2021/22" (Calc.TaxYear 2021) (Calc.tysTaxYear tys)
            assertEqual "Two same-day sells count as 1 disposal" 1 (Calc.tysDisposalCount tys)
            assertEqual "Gross proceeds £1,400" 1400 (Calc.tysGrossProceeds tys)
            assertEqual "Allowable costs £937.50" (1875 / 2) (Calc.tysAllowableCosts tys)
            assertEqual "Net gain £462.50" (925 / 2) (Calc.tysNetGain tys)
            assertEqual "Closing pool is (5100, 562.50)" (Calc.S104Pool 5100 (1125 / 2)) (Calc.tysClosingPool tys)
            case Calc.tysDisposals tys of
              [md] -> do
                assertEqual
                  "Matched wholly under SameDay"
                  [Calc.MatchPiece Calc.SameDay 1500 (1875 / 2)]
                  (Calc.mdMatches md)
                assertEqual
                  "Post-disposal pool includes excess 100 tokens (£62.50)"
                  (Calc.S104Pool 5100 (1125 / 2))
                  (Calc.mdPoolAfter md)
              other -> assertFailure $ "Expected 1 disposal, got " ++ show (length other)
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CRYPTO22254 (Daniel - same-day match overflowing into S104 pool)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22254.journal" "TOKEND"
        assertEqual "Final S104 pool is (7500, 937.50)" (Calc.S104Pool 7500 (1875 / 2)) (Calc.crFinalPool report)
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Tax year is 2020/21" (Calc.TaxYear 2020) (Calc.tysTaxYear tys)
            assertEqual "Same-day sells count as 1 disposal" 1 (Calc.tysDisposalCount tys)
            assertEqual "Gross proceeds £642" 642 (Calc.tysGrossProceeds tys)
            assertEqual "Allowable costs £562.50" (1125 / 2) (Calc.tysAllowableCosts tys)
            assertEqual "Total gains £79.50" (159 / 2) (Calc.tysTotalGains tys)
            assertEqual "Total losses £0" 0 (Calc.tysTotalLosses tys)
            assertEqual "Net gain £79.50" (159 / 2) (Calc.tysNetGain tys)
            case Calc.tysDisposals tys of
              [md] ->
                assertEqual
                  "Matched 6,500 SameDay (£500) + 500 Section104 (£62.50)"
                  [ Calc.MatchPiece Calc.SameDay 6500 500,
                    Calc.MatchPiece Calc.Section104 500 (125 / 2)
                  ]
                  (Calc.mdMatches md)
              other -> assertFailure $ "Expected 1 disposal, got " ++ show (length other)
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "Same-day sell recorded before buy with empty S104 pool succeeds" $ do
        let d = fromGregorian 2024 6 10
            rows =
              [ mkTradeRow d Lib.Sell "GOOG" 100 1200 10,
                mkTradeRow d Lib.Buy "GOOG" 100 1000 5
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool remains empty" Calc.emptyPool (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys] -> do
                assertEqual "Allowable costs £1,015 (£1,005 buy + £10 sell fee)" 1015 (Calc.tysAllowableCosts tys)
                assertEqual "Net gain £185" 185 (Calc.tysNetGain tys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Same-day partial match apportions buy fees and stamp duty pro-rata" $ do
        let d = fromGregorian 2024 6 10
            buy1 = (mkTradeRow d Lib.Buy "BARC" 100 1000 10) {trTax = 5}
            buy2 = (mkTradeRow d Lib.Buy "BARC" 100 1200 10) {trTax = 6}
            sell = mkTradeRow d Lib.Sell "BARC" 150 1800 15
        case Calc.calculateCgt [buy1, sell, buy2] of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            -- Total acquired: 200 shares for £2,231. 150/200 matched -> 6693/4; 50/200 left -> 2231/4.
            assertEqual "Remaining 50 shares carry 1/4 of cost + fees + tax" (Calc.S104Pool 50 (2231 / 4)) (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys] -> do
                assertEqual "Allowable cost is 6693/4 + 15 = 6753/4" (6753 / 4) (Calc.tysAllowableCosts tys)
                assertEqual "Gain is 1800 - 6753/4 = 447/4" (447 / 4) (Calc.tysNetGain tys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Intra-day stock split acts as a boundary between pre-split and post-split trades" $ do
        let d = fromGregorian 2024 6 10
            rows =
              [ mkTradeRow d Lib.Buy "GSK" 100 1000 0,
                RestructuringRow d "GSK" 100 200,
                mkTradeRow d Lib.Sell "GSK" 50 400 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool is (150, 750)" (Calc.S104Pool 150 750) (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys] -> do
                assertEqual "Allowable cost £250" 250 (Calc.tysAllowableCosts tys)
                assertEqual "Gain £150" 150 (Calc.tysNetGain tys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other)
    ]

testCalcBedAndBreakfast :: TestTree
testCalcBedAndBreakfast =
  testGroup
    "30-day Bed & Breakfast matching (s.106A(5) & s.106A(6))"
    [ testCase "HMRC CG51590 Example 1 (Ms Davy - cross-tax-year B&B + S104 disposal)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example1.journal" "ACME"
        assertEqual "Final pool is (300, 444)" (Calc.S104Pool 300 444) (Calc.crFinalPool report)
        case Calc.crTaxYears report of
          [tys1, tys2] -> do
            assertEqual "Year 1 is 2021/22" (Calc.TaxYear 2021) (Calc.tysTaxYear tys1)
            assertEqual "Year 1 allowable costs £6,790" 6790 (Calc.tysAllowableCosts tys1)
            assertEqual "Year 1 gain £60" 60 (Calc.tysNetGain tys1)
            assertEqual "Year 1 closing pool untouched at (2500, 3700)" (Calc.S104Pool 2500 3700) (Calc.tysClosingPool tys1)
            case Calc.tysDisposals tys1 of
              [md1] ->
                assertEqual
                  "Year 1 disposal matched B&B against 2022-04-07"
                  [Calc.MatchPiece (Calc.BedAndBreakfast (fromGregorian 2022 4 7)) 2000 6790]
                  (Calc.mdMatches md1)
              other -> assertFailure $ "Expected 1 disposal in 2021/22, got " ++ show (length other)

            assertEqual "Year 2 is 2022/23" (Calc.TaxYear 2022) (Calc.tysTaxYear tys2)
            assertEqual "Year 2 allowable costs £3,256" 3256 (Calc.tysAllowableCosts tys2)
            assertEqual "Year 2 gain £4,444" 4444 (Calc.tysNetGain tys2)
            assertEqual "Year 2 closing pool (300, 444)" (Calc.S104Pool 300 444) (Calc.tysClosingPool tys2)
          other -> assertFailure $ "Expected 2 tax years, got " ++ show (length other),
      testCase "HMRC HS284 Example 2 (Mr Schneider - partial B&B loss + partial S104 gain)" $ do
        report <- calcFixture "test/fixtures/hmrc-hs284-example2.journal" "MESO"
        assertEqual "Final pool is (6000, 6000)" (Calc.S104Pool 6000 6000) (Calc.crFinalPool report)
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Tax year is 2021/22" (Calc.TaxYear 2021) (Calc.tysTaxYear tys)
            assertEqual "Allowable costs £4,350" 4350 (Calc.tysAllowableCosts tys)
            assertEqual "Net gain £1,650" 1650 (Calc.tysNetGain tys)
            case Calc.tysDisposals tys of
              [md] ->
                assertEqual
                  "Matched 500 B&B (£850) + 3,500 S104 (£3,500)"
                  [ Calc.MatchPiece (Calc.BedAndBreakfast (fromGregorian 2021 9 11)) 500 850,
                    Calc.MatchPiece Calc.Section104 3500 3500
                  ]
                  (Calc.mdMatches md)
              other -> assertFailure $ "Expected 1 disposal, got " ++ show (length other)
          other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "HMRC CRYPTO22253 (Rachel - FIFO B&B across two disposals and three buys)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22253.journal" "TOKENC"
        assertEqual "Final pool is (2200, 1060)" (Calc.S104Pool 2200 1060) (Calc.crFinalPool report)
        case Calc.crTaxYears report of
          [tys1, tys2] -> do
            assertEqual "Year 1 is 2020/21" (Calc.TaxYear 2020) (Calc.tysTaxYear tys1)
            assertEqual "Year 1 allowable costs £235" 235 (Calc.tysAllowableCosts tys1)
            assertEqual "Year 1 gain £165" 165 (Calc.tysNetGain tys1)
            assertEqual "Year 1 closing pool (2000, 1000)" (Calc.S104Pool 2000 1000) (Calc.tysClosingPool tys1)

            assertEqual "Year 2 is 2021/22" (Calc.TaxYear 2021) (Calc.tysTaxYear tys2)
            assertEqual "Year 2 allowable costs £130" 130 (Calc.tysAllowableCosts tys2)
            assertEqual "Year 2 gain £20" 20 (Calc.tysNetGain tys2)
            assertEqual "Year 2 closing pool (2200, 1060)" (Calc.S104Pool 2200 1060) (Calc.tysClosingPool tys2)
          other -> assertFailure $ "Expected 2 tax years, got " ++ show (length other),
      testCase "HMRC CRYPTO22255 (Melanie - partial B&B + repeating-decimal S104 pool)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22255.journal" "TOKENE"
        assertEqual "Final pool is (10500, 150000)" (Calc.S104Pool 10500 150000) (Calc.crFinalPool report)
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "Exact allowable costs £67,500" 67500 (Calc.tysAllowableCosts tys)
            assertEqual "Exact gain £92,500" 92500 (Calc.tysNetGain tys)
          other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "HMRC CRYPTO22256 (Gulferaz - combined SameDay, B&B, and S104)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22256.journal" "TOKENF"
        assertEqual "Final pool is (10000, 345000/11)" (Calc.S104Pool 10000 (345000 / 11)) (Calc.crFinalPool report)
        case Calc.crTaxYears report of
          [tys] -> do
            assertEqual "3 disposals in 2021/22" 3 (Calc.tysDisposalCount tys)
            assertEqual "Total gains £25,000" 25000 (Calc.tysTotalGains tys)
            assertEqual "Exact losses 1800000/11" (1800000 / 11) (Calc.tysTotalLosses tys)
            assertEqual "Penny-rounded losses £163,636.36" 163636.36 (Calc.roundToPence (Calc.tysTotalLosses tys))
            assertEqual "Penny-rounded allowable costs £538,636.36" 538636.36 (Calc.roundToPence (Calc.tysAllowableCosts tys))
          other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "HMRC CRYPTO22257 (Elina - crypto-to-crypto exchanges across TOKENG and TOKENH)" $ do
        reportG <- calcFixture "test/fixtures/hmrc-crypto22257.journal" "TOKENG"
        case Calc.crTaxYears reportG of
          [tysG] -> do
            assertEqual "TOKENG total gains £280" 280 (Calc.tysTotalGains tysG)
            assertEqual "TOKENG total losses £120" 120 (Calc.tysTotalLosses tysG)
            assertEqual "TOKENG net gain £160" 160 (Calc.tysNetGain tysG)
            assertEqual "TOKENG allowable costs £5,770" 5770 (Calc.tysAllowableCosts tysG)
          other -> assertFailure $ "Expected 1 TOKENG tax year, got " ++ show (length other)

        reportH <- calcFixture "test/fixtures/hmrc-crypto22257.journal" "TOKENH"
        assertEqual "TOKENH final pool is empty" Calc.emptyPool (Calc.crFinalPool reportH)
        case Calc.crTaxYears reportH of
          [tysH] -> do
            assertEqual "TOKENH penny-rounded gains £284.67" 284.67 (Calc.roundToPence (Calc.tysTotalGains tysH))
            assertEqual "TOKENH penny-rounded losses £1,416.67" 1416.67 (Calc.roundToPence (Calc.tysTotalLosses tysH))
            assertEqual "TOKENH allowable costs £6,040" 6040 (Calc.tysAllowableCosts tysH)
          other -> assertFailure $ "Expected 1 TOKENH tax year, got " ++ show (length other),
      testCase "30-day boundary: day +30 matches via B&B whereas day +31 falls through to S104" $ do
        let rows30 =
              [ mkTradeRow (fromGregorian 2024 1 1) Lib.Buy "GOOG" 100 1000 0,
                mkTradeRow (fromGregorian 2024 6 1) Lib.Sell "GOOG" 50 750 0,
                mkTradeRow (fromGregorian 2024 7 1) Lib.Buy "GOOG" 50 600 0 -- +30 days
              ]
            rows31 =
              [ mkTradeRow (fromGregorian 2024 1 1) Lib.Buy "GOOG" 100 1000 0,
                mkTradeRow (fromGregorian 2024 6 1) Lib.Sell "GOOG" 50 750 0,
                mkTradeRow (fromGregorian 2024 7 2) Lib.Buy "GOOG" 50 600 0 -- +31 days
              ]
        case (Calc.crTaxYears <$> Calc.calculateCgt rows30, Calc.crTaxYears <$> Calc.calculateCgt rows31) of
          (Right [tys30], Right [tys31]) -> do
            assertEqual "Day +30 uses £600 B&B cost -> £150 gain" 150 (Calc.tysNetGain tys30)
            assertEqual "Day +31 uses £500 S104 cost -> £250 gain" 250 (Calc.tysNetGain tys31)
          other -> assertFailure $ "Unexpected calculation result: " ++ show other,
      testCase "2-for-1 stock split inside 30-day B&B window normalizes quantities and costs (s.106A(6))" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "GSK" 150 1500 0,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "GSK" 100 1500 0,
                RestructuringRow (fromGregorian 2023 6 10) "GSK" 50 100,
                mkTradeRow (fromGregorian 2023 6 20) Lib.Buy "GSK" 120 600 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            -- 120 post-split shares = 60 pre-split shares (£600 B&B) + 40 pre-split S104 (£400) = £1,000 cost
            -- Remaining S104: (150 - 40) * 2 = 220 post-split shares, cost £1,100
            assertEqual "Final post-split pool is (220, 1100)" (Calc.S104Pool 220 1100) (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys] -> do
                assertEqual "Allowable costs £1,000" 1000 (Calc.tysAllowableCosts tys)
                assertEqual "Net gain £500" 500 (Calc.tysNetGain tys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "1-for-10 share consolidation inside 30-day B&B window normalizes quantities and costs (s.106A(6))" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "TSCO" 200 2000 0,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "TSCO" 100 1500 0,
                RestructuringRow (fromGregorian 2023 6 10) "TSCO" 100 10,
                mkTradeRow (fromGregorian 2023 6 20) Lib.Buy "TSCO" 6 900 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            -- 6 post-consolidation shares = 60 pre-consolidation shares (£900 B&B) + 40 S104 (£400) = £1,300 cost
            -- Remaining S104: (200 - 40) / 10 = 16 post-consolidation shares, cost £1,600
            assertEqual "Final post-consolidation pool is (16, 1600)" (Calc.S104Pool 16 1600) (Calc.crFinalPool report)
            case Calc.crTaxYears report of
              [tys] -> do
                assertEqual "Allowable costs £1,300" 1300 (Calc.tysAllowableCosts tys)
                assertEqual "Net gain £200" 200 (Calc.tysNetGain tys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Morgan Stanley (MSSB) synthetic example matches cgt-calc across all 4 tax years" $ do
        report <- calcFixture "examples/mssb/mssb.journal" "GOOG"
        assertEqual "Final pool qty is 14 GOOG" 14 (Calc.poolQty (Calc.crFinalPool report))
        assertEqual "Final pool cost rounds to £1,454.07" 1454.07 (Calc.roundToPence (Calc.poolCost (Calc.crFinalPool report)))
        case Calc.crTaxYears report of
          [tys21, tys22, tys24, tys25] -> do
            assertEqual "2021/22 net gain £89.97" 89.97 (Calc.roundToPence (Calc.tysNetGain tys21))
            assertEqual "2022/23 net loss -£19.64" (-19.64) (Calc.roundToPence (Calc.tysNetGain tys22))
            assertEqual "2022/23 closing pool cost £896.69" 896.69 (Calc.roundToPence (Calc.poolCost (Calc.tysClosingPool tys22)))
            assertEqual "2024/25 net gain £42.53" 42.53 (Calc.roundToPence (Calc.tysNetGain tys24))
            -- On 2025-03-28, 2 of the 3 sold shares match forward to 2025-04-25 via B&B, so only 1 share
            -- leaves the 13-share S104 pool -> 12 GOOG (£1,191.97) in the S104 pool on 5 April 2025.
            assertEqual "2024/25 closing S104 pool qty is 12 GOOG" 12 (Calc.poolQty (Calc.tysClosingPool tys24))
            assertEqual "2024/25 closing S104 pool cost £1,191.97" 1191.97 (Calc.roundToPence (Calc.poolCost (Calc.tysClosingPool tys24)))
            assertEqual "2025/26 net loss -£22.41" (-22.41) (Calc.roundToPence (Calc.tysNetGain tys25))
            assertEqual "2025/26 allowable costs £585.34" 585.34 (Calc.roundToPence (Calc.tysAllowableCosts tys25))
          other -> assertFailure $ "Expected 4 tax years, got " ++ show (length other)
    ]

testAccountQueryFiltering :: TestTree
testAccountQueryFiltering =
  testGroup
    "Account query filtering (--account)"
    [ testCase "Default query excludes ISA/LISA/JISA/SIPP/pension while keeping GIA and Visa" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2024-05-01 GIA buy",
                "  assets:broker:gia       10 GOOG @ £100",
                "  assets:cash",
                "",
                "2024-05-02 ISA buy (should be ignored)",
                "  assets:vanguard:ISA     50 GOOG @ £100",
                "  assets:vanguard:cash",
                "",
                "2024-05-03 LISA & SIPP & pension buys (should be ignored)",
                "  assets:ajbell:lisa      20 GOOG @ £100",
                "  assets:hl:jisa          15 GOOG @ £100",
                "  assets:ii:SIPP          30 GOOG @ £100",
                "  assets:work:pension     40 GOOG @ £100",
                "  assets:stocks-isa       25 GOOG @ £100",
                "  assets:cash",
                "",
                "2024-05-04 Visa subaccount is NOT falsely matched as ISA",
                "  assets:broker:visa       5 GOOG @ £120",
                "  assets:cash",
                "",
                "2024-06-01 GIA sell",
                "  assets:broker:gia       -5 GOOG @ £150",
                "  assets:cash",
                "",
                "2024-06-02 ISA sell (should be ignored)",
                "  assets:vanguard:ISA    -50 GOOG @ £200",
                "  assets:vanguard:cash"
              ]
        let rows = Lib.extractJournalRows (defaultOptions {Lib.commodities = ["GOOG"]}) journal
        assertEqual "Only GIA + Visa trades extracted (3 rows)" 3 (length rows)
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report ->
            -- Pool had 10 (£1,000) + 5 (£600) = 15 GOOG (£1,600); sold 5 -> remaining 10 GOOG (£1,066.67)
            assertEqual "Final S104 pool has 10 GOOG" 10 (Calc.poolQty (Calc.crFinalPool report)),
      testCase "Supports plain account regexes and account/posting tag queries" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "account assets:custom-wrapper  ; tax-exempt:",
                "",
                "2024-05-01 Taxable buy",
                "  assets:broker:main      10 GOOG @ £100",
                "  assets:cash",
                "",
                "2024-05-02 Tagged exempt buy",
                "  assets:custom-wrapper   99 GOOG @ £100",
                "  assets:cash"
              ]
        qBare <- either assertFailure pure (Lib.parseAccountQuery "assets:broker:main")
        let bareRows = Lib.extractJournalRows (defaultOptions {Lib.commodities = ["GOOG"], Lib.accountQuery = qBare}) journal
        assertEqual "Bare account regex selects 1 row" 1 (length bareRows)

        qTag <- either assertFailure pure (Lib.parseAccountQuery "acct:^assets not:tag:tax-exempt")
        let tagRows = Lib.extractJournalRows (defaultOptions {Lib.commodities = ["GOOG"], Lib.accountQuery = qTag}) journal
        assertEqual "Inherited account tag exclusion selects 1 row" 1 (length tagRows),
      testCase "Rejects date: and inacct: filters in parseAccountQuery" $ do
        case Lib.parseAccountQuery "acct:^assets date:2024" of
          Left err -> assertBool "Explains Section 104 history requirement" ("Section 104" `T.isInfixOf` T.pack err)
          Right _ -> assertFailure "Expected date: query to be rejected"
        case Lib.parseAccountQuery "acct:^assets date2:2024/04/06-2025/04/05" of
          Left _ -> pure ()
          Right _ -> assertFailure "Expected date2: query to be rejected"
        case Lib.parseAccountQuery "inacct:assets:broker" of
          Left _ -> pure ()
          Right _ -> assertFailure "Expected inacct: query option to be rejected"
    ]

testMultiCommodity :: TestTree
testMultiCommodity =
  testGroup
    "Multi-commodity discovery, calculation, & rendering"
    [ testCase "isCurrencyCommodity excludes ISO-4217/symbols/pence while keeping equity & crypto tickers" $ do
        mapM_
          (\curr -> assertBool ("Expected currency: " ++ T.unpack curr) (Lib.isCurrencyCommodity "£" curr))
          ["£", "$", "€", "¥", "US$", "HK$", "₹", "GBP", "gbp", "GBp", "GBX", "USD", "EUR", "CHF", "JPY", "PLN", "COP", "ALL", "GGP", "JEP", "IMP", "kr", "zł", "Kč", "lei", "Ft"]
        mapM_
          (\ticker -> assertBool ("Expected non-currency ticker: " ++ T.unpack ticker) (not (Lib.isCurrencyCommodity "£" ticker)))
          ["GOOG", "MSFT", "AAPL", "TOKENG", "TOKENH", "V", "L", "P", "Q", "R", "S", "MT", "RM", "KM"],
      testCase "Auto-discovers non-currency commodities in matched accounts and respects explicit -c overrides" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2024-05-01 Multi-currency & multi-stock journal",
                "  assets:broker:gia      10 GOOG @ $150",
                "  assets:broker:gia      20 MSFT @ £300",
                "  assets:broker:gia       5 COP @ $100",
                "  assets:vanguard:ISA    50 NVDA @ £100",
                "  assets:broker:cash  -2000 $",
                "  assets:broker:cash  -6000 GBP",
                "  assets:broker:cash   -500 EUR",
                "  equity:opening"
              ]
        -- Auto-discovery excludes $, GBP, EUR, ISA-only NVDA, and ISO-4217 colliding COP
        assertEqual
          "Auto-discovered sorted non-currency GIA tickers"
          ["GOOG", "MSFT"]
          (Lib.resolveCommodities defaultOptions journal)
        -- Explicit -c COP -c GOOG includes COP and preserves explicit CLI order
        assertEqual
          "Explicit -c overrides ISO-4217 currency exclusion"
          ["COP", "GOOG"]
          (Lib.resolveCommodities (defaultOptions {Lib.commodities = ["COP", "GOOG"]}) journal),
      testCase "HMRC CRYPTO22257 auto-discovers TOKENG + TOKENH and aggregates cross-commodity CGT" $ do
        portRes <- Lib.readJournalPortfolio "test/fixtures/hmrc-crypto22257.journal" defaultOptions
        (comms, rows) <- either assertFailure pure portRes
        assertEqual "Discovers TOKENG and TOKENH" ["TOKENG", "TOKENH"] comms
        assertEqual "Extracts all 13 trade rows across both tokens" 13 (length rows)
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} -> do
            assertEqual
              "Final pools for TOKENG and TOKENH"
              [("TOKENG", Calc.S104Pool 99730 298890), ("TOKENH", Calc.emptyPool)]
              pcrFinalPools
            case pcrTaxYears of
              [ptys] -> do
                assertEqual "5 combined disposals in 2021/22" 5 (Calc.ptysDisposalCount ptys)
                assertEqual "Combined gross proceeds £10,838" 10838 (Calc.ptysGrossProceeds ptys)
                assertEqual "Combined allowable costs £11,810" 11810 (Calc.ptysAllowableCosts ptys)
                assertEqual "Combined gains 1694/3 (£564.67)" (1694 / 3) (Calc.ptysTotalGains ptys)
                assertEqual "Combined losses 4610/3 (£1,536.67)" (4610 / 3) (Calc.ptysTotalLosses ptys)
                assertEqual "Combined net loss -£972" (-972) (Calc.ptysNetGain ptys)
                assertEqual "Taxable gain £0" (Just 0) (Calc.ptysTaxableGain ptys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other)
        case Calc.renderPortfolioTextReport comms "£" rows of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Header lists both commodities on subtitle line" (T.isInfixOf "Commodities (2): TOKENG, TOKENH" txt)
            assertBool "Shows Closing S104 pools section" (T.isInfixOf "Closing S104 pools:" txt)
            assertBool "Shows 0 TOKENH in year Closing S104 pools" (T.isInfixOf "0 TOKENH (cost £0.00)" txt)
            assertBool "Shows Final Section 104 pools section" (T.isInfixOf "Final Section 104 pools:\n  - 99730 TOKENG" txt),
      testCase "Cross-commodity 2024/25 Budget split & single AEA deduction across GIA stocks" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2024-05-01 Buy GOOG, MSFT, NVDA in GIA + AAPL in ISA",
                "  assets:broker:gia      10 GOOG @ £100",
                "  assets:broker:gia      10 MSFT @ £200",
                "  assets:broker:gia      10 NVDA @ £300",
                "  assets:vanguard:ISA    50 AAPL @ £100",
                "  assets:cash",
                "",
                "2024-10-15 Pre-Budget GOOG gain +£2,500",
                "  assets:broker:gia     -10 GOOG @ £350",
                "  assets:cash",
                "",
                "2024-11-15 Post-Budget MSFT gain +£2,000 and NVDA loss -£500 (plus ignored ISA sell)",
                "  assets:broker:gia     -10 MSFT @ £400",
                "  assets:broker:gia     -10 NVDA @ £250",
                "  assets:vanguard:ISA   -50 AAPL @ £500",
                "  assets:cash"
              ]
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions journal
        assertEqual "Discovers GIA tickers only" ["GOOG", "MSFT", "NVDA"] comms
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} ->
            case pcrTaxYears of
              [ptys] -> do
                -- Each stock individually had gain <= £3,000 AEA, so single-stock runs would report £0 taxable!
                -- Combined: +£2,500 + £2,000 - £500 = £4,000 net gain -> £1,000 taxable after single £3,000 AEA!
                assertEqual "Pre-Budget gains £2,500" 2500 (Calc.portfolioGainsBeforeAutumnBudget2024 ptys)
                assertEqual "Post-Budget gains £2,000" 2000 (Calc.portfolioGainsFromAutumnBudget2024 ptys)
                assertEqual "Total gains £4,500" 4500 (Calc.ptysTotalGains ptys)
                assertEqual "Total losses £500" 500 (Calc.ptysTotalLosses ptys)
                assertEqual "Net gain £4,000" 4000 (Calc.ptysNetGain ptys)
                assertEqual "Taxable gain after single £3,000 AEA is £1,000" (Just 1000) (Calc.ptysTaxableGain ptys)
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Apportions shared transaction fee across multi-asset swap legs without double-counting" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2024-06-01 Swap TOKENG for TOKENH with £10 fee",
                "  assets:broker   -1000 TOKENG @@ £3200",
                "  assets:broker   10000 TOKENH @@ £3200",
                "  expenses:fees     £10",
                "  assets:cash      -£10"
              ]
        let rows = Lib.extractJournalRows defaultOptions journal
        case rows of
          [r1@TradeRow {}, r2@TradeRow {}] -> do
            assertEqual "First leg is Sell TOKENG" (Lib.Sell, "TOKENG") (trType r1, trCommodity r1)
            assertEqual "Second leg is Buy TOKENH" (Lib.Buy, "TOKENH") (trType r2, trCommodity r2)
            assertEqual "Total fees across both legs equals £10 (not £20)" 10 (trExpenses r1 + trExpenses r2)
            assertEqual "Equal-value legs each get £5 fee" (5, 5) (trExpenses r1, trExpenses r2)
          other -> assertFailure $ "Expected 2 TradeRows, got " ++ show (length other),
      testCase "rebaseSplits tracks split multipliers independently per commodity" $ do
        let d1 = fromGregorian 2022 6 1
            d2 = fromGregorian 2022 7 15
            d3 = fromGregorian 2022 8 1
            rows =
              [ mkTradeRow d1 Lib.Buy "GOOG" 2 4000 0,
                mkTradeRow d1 Lib.Buy "AAPL" 3 1200 0,
                mkTradeRow d1 Lib.Buy "MSFT" 5 1000 0,
                RestructuringRow d2 "GOOG" 2 40, -- 20:1 GOOG split
                RestructuringRow d3 "AAPL" 3 12 -- 4:1 AAPL split
              ]
            rebased = Lib.rebaseSplits rows
        assertEqual
          "GOOG->40, AAPL->12, MSFT->5 (unsplit)"
          [("GOOG", 40), ("AAPL", 12), ("MSFT", 5)]
          [(trCommodity r, trQty r) | r@TradeRow {} <- rebased],
      testCase "Cash-only journal with auto-discovery renders clean empty-portfolio message" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2024-05-01 Salary",
                "  assets:bank     £3000",
                "  income:salary"
              ]
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions journal
        assertEqual "No non-currency commodities" [] comms
        assertEqual "No trade rows" [] rows
        case Calc.renderPortfolioTextReport comms "£" rows of
          Left err -> assertFailure err
          Right ls ->
            assertBool
              "Explains no non-currency commodities found"
              (T.isInfixOf "No non-currency commodities found in matched accounts." (T.unlines ls)),
      testCase "Wraps long multi-commodity header at 80 columns and omits depleted final pools" $ do
        let manyComms = ["TICKER" <> T.pack (printf "%02d" i) | i <- [1 :: Int .. 15]]
            dBuy = fromGregorian 2024 5 1
            dSell = fromGregorian 2024 6 1
            rows =
              [ mkTradeRow dBuy Lib.Buy "TICKER01" 10 100 0,
                mkTradeRow dSell Lib.Sell "TICKER01" 10 150 0,
                mkTradeRow dBuy Lib.Buy "TICKER02" 5 200 0
              ]
        case Calc.renderPortfolioTextReport manyComms "£" rows of
          Left err -> assertFailure err
          Right ls -> do
            let headerChunk = take 5 ls
            assertBool "All header lines fit within 80 columns" (all (\l -> T.length l <= 80) headerChunk)
            assertBool "Wraps onto indented continuation line" (any (T.isPrefixOf "  TICKER") ls)
            let txt = T.unlines ls
            assertBool "Final pools shows remaining TICKER02" (T.isInfixOf "Final Section 104 pools:\n  - 5 TICKER02" txt)
            assertBool "Final pools omits depleted TICKER01" (not (T.isInfixOf "  - 0 TICKER01" (snd (T.breakOn "Final Section 104 pools:" txt))))
    ]

testSpinOffs :: TestTree
testSpinOffs =
  testGroup
    "Corporate spin-offs / demergers (s.127, s.129-s.130)"
    [ testCase "Worked GE -> GEHC -> GEV fixture apportions S104 pools across consolidation and two spin-offs" $ do
        portRes <- Lib.readJournalPortfolio "test/fixtures/spinoff-ge.journal" defaultOptions
        (comms, rows) <- either assertFailure pure portRes
        assertEqual "Discovers GE, GEHC, GEV" ["GE", "GEHC", "GEV"] comms
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} -> do
            assertEqual
              "Final pools: 6 GE (£288), 0 GEHC, 0 GEV"
              [ ("GE", Calc.S104Pool 6 288),
                ("GEHC", Calc.emptyPool),
                ("GEV", Calc.emptyPool)
              ]
              pcrFinalPools
            case pcrTaxYears of
              [ptys] -> do
                assertEqual "3 disposals in 2024/25" 3 (Calc.ptysDisposalCount ptys)
                assertEqual "Proceeds £1,120" 1120 (Calc.ptysGrossProceeds ptys)
                assertEqual "Allowable costs £512" 512 (Calc.ptysAllowableCosts ptys)
                assertEqual "Total gains £608" 608 (Calc.ptysTotalGains ptys)
              other -> assertFailure $ "Expected 1 disposal tax year, got " ++ show (length other)
        -- Single-commodity -c GEV still expands GE + GEHC spin-off family for exact cost basis
        gevRes <- Lib.readJournalPortfolio "test/fixtures/spinoff-ge.journal" (defaultOptions {Lib.commodities = ["GEV"]})
        (gevComms, gevRows) <- either assertFailure pure gevRes
        assertEqual "Resolved commodity is GEV only" ["GEV"] gevComms
        case Calc.calculatePortfolioCgt gevComms gevRows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} ->
            case pcrTaxYears of
              [ptys] -> do
                assertEqual "GEV-only allowable cost is £120" 120 (Calc.ptysAllowableCosts ptys)
                assertEqual "GEV-only gain is £230" 230 (Calc.ptysTotalGains ptys)
              other -> assertFailure $ "Expected 1 tax year for GEV, got " ++ show (length other)
        case Calc.calculateCommodityCgt "GEV" gevRows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right gevSingleRep ->
            case Calc.crTaxYears gevSingleRep of
              [tys] -> do
                assertEqual "calculateCommodityCgt GEV allowable cost is £120" 120 (Calc.tysAllowableCosts tys)
                assertEqual "calculateCommodityCgt GEV gain is £230" 230 (Calc.tysTotalGains tys)
              other -> assertFailure $ "Expected 1 tax year from calculateCommodityCgt, got " ++ show (length other)
        -- cgt-calc format emits SPIN_OFF rows
        let cgtCalcLines = concatMap (Lib.rowToLine Lib.OutputKapjiCgtCalc) rows
        assertBool
          "Emits SPIN_OFF for GEHC"
          (any (T.isPrefixOf "2023-01-04,SPIN_OFF,GEHC,5.0000,,0.0000,GBP") cgtCalcLines)
        assertBool
          "Emits SPIN_OFF for GEV"
          (any (T.isPrefixOf "2024-04-02,SPIN_OFF,GEV,2.5000,,0.0000,GBP") cgtCalcLines)
        -- approximateSpinOffs produces exact same gains when fed back through calculatePortfolioCgt
        case Calc.approximateSpinOffs rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right (warns, approxRows) -> do
            assertEqual "No warnings when parent had no pre-spinoff disposals" [] warns
            case Calc.calculatePortfolioCgt comms approxRows of
              Left err -> assertFailure (Calc.formatCalcError err)
              Right approxRep ->
                assertEqual
                  "Approximated rows yield identical final pools"
                  [ ("GE", Calc.S104Pool 6 288),
                    ("GEHC", Calc.emptyPool),
                    ("GEV", Calc.emptyPool)
                  ]
                  (Calc.pcrFinalPools approxRep),
      testCase "Simultaneous multi-child spin-off apportions parent cost across all children at once" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2022-01-10 Buy PARENT",
                "  assets:broker  100 PARENT @ £10",
                "  assets:cash   -£1000",
                "",
                "P 2023-06-01 PARENT £7",
                "P 2023-06-01 CHILDA £4",
                "P 2023-06-01 CHILDB £2",
                "",
                "2023-06-01 Simultaneous demerger  ; spinoff: PARENT",
                "  assets:broker  50 CHILDA",
                "  assets:broker  50 CHILDB",
                "  equity:splits"
              ]
        -- Market values: 100*£7 = £700 (70%), 50*£4 = £200 (20%), 50*£2 = £100 (10%)
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions journal
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} ->
            assertEqual
              "70% / 20% / 10% simultaneous apportionment of £1,000"
              [ ("CHILDA", Calc.S104Pool 50 200),
                ("CHILDB", Calc.S104Pool 50 100),
                ("PARENT", Calc.S104Pool 100 700)
              ]
              pcrFinalPools,
      testCase "TCGA 1992 s.130(1)(a): spin-off booked before first trading day uses first day both are quoted" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2021-02-04 Buy GE",
                "  assets:broker  10 GE @ £60",
                "  assets:cash   -£600",
                "",
                "; Cum-spinoff GE price on April 1; regular-way trading for GEV begins April 2",
                "P 2024-04-01 GE £150",
                "P 2024-04-02 GE £120",
                "P 2024-04-02 GEV £120",
                "",
                "2024-04-01 GEV spin-off  ; spinoff: GE",
                "  assets:broker  2.5 GEV =* 2.5 GEV",
                "  equity:splits"
              ]
        -- Uses 2024-04-02 prices (£120 and £120): 10*120 = £1200 (80%), 2.5*120 = £300 (20%)
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions journal
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} ->
            assertEqual
              "Uses 2024-04-02 ex-spinoff GE + GEV prices (80% / 20% of £600)"
              [ ("GE", Calc.S104Pool 10 480),
                ("GEV", Calc.S104Pool (5 / 2) 120)
              ]
              pcrFinalPools,
      testCase "equity:splits:GE on GE itself stays a stock split while on GEHC it is a spin-off" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2021-01-01 Buy GE",
                "  assets:broker  80 GE @ £10",
                "  assets:cash   -£800",
                "",
                "2021-08-02 GE 1:8 consolidation using subaccount",
                "  assets:broker  -70 GE =* 10 GE",
                "  equity:splits:GE",
                "",
                "P 2023-01-04 GE £60",
                "P 2023-01-04 GEHC £40",
                "",
                "2023-01-04 GEHC spin-off using subaccount",
                "  assets:broker  5 GEHC =* 5 GEHC",
                "  equity:splits:GE"
              ]
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions journal
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} ->
            assertEqual
              "Consolidates GE to 10 then apportions £600 / £200"
              [ ("GE", Calc.S104Pool 10 600),
                ("GEHC", Calc.S104Pool 5 200)
              ]
              pcrFinalPools,
      testCase "Validates missing market price, empty parent pool, and partial-sale approximation warnings" $ do
        -- Missing child market price
        jMissingPrice <-
          readJournal'' $
            T.unlines
              [ "2021-01-01 Buy GE",
                "  assets:broker  10 GE @ £50",
                "  assets:cash   -£500",
                "P 2023-01-04 GE £60",
                "2023-01-04 Spin-off missing GEHC price  ; spinoff: GE",
                "  assets:broker  5 GEHC",
                "  equity:splits"
              ]
        let (_, rMissing) = Lib.extractJournalPortfolio defaultOptions jMissingPrice
        case Calc.calculatePortfolioCgt [] rMissing of
          Left Calc.InvalidSpinOff {} -> pure ()
          other -> assertFailure $ "Expected InvalidSpinOff for missing price, got " ++ show other

        -- Empty parent S104 pool
        jEmptyParent <-
          readJournal'' $
            T.unlines
              [ "P 2023-01-04 GE £60",
                "P 2023-01-04 GEHC £40",
                "2023-01-04 Spin-off without holding GE  ; spinoff: GE",
                "  assets:broker  5 GEHC",
                "  equity:splits"
              ]
        let (_, rEmpty) = Lib.extractJournalPortfolio defaultOptions jEmptyParent
        case Calc.calculatePortfolioCgt [] rEmpty of
          Left Calc.InvalidSpinOff {} -> pure ()
          other -> assertFailure $ "Expected InvalidSpinOff for empty parent pool, got " ++ show other

        -- Partial sale before spin-off emits warning in approximateSpinOffs
        jPartialSell <-
          readJournal'' $
            T.unlines
              [ "2021-01-01 Buy GE",
                "  assets:broker  20 GE @ £50",
                "  assets:cash   -£1000",
                "2022-01-01 Sell half GE",
                "  assets:broker  -10 GE @ £60",
                "  assets:cash    £600",
                "P 2023-01-04 GE £60",
                "P 2023-01-04 GEHC £40",
                "2023-01-04 Spin-off after partial sale  ; spinoff: GE",
                "  assets:broker  5 GEHC",
                "  equity:splits",
                "2024-01-01 Sell remaining GE",
                "  assets:broker  -10 GE @ £70",
                "  assets:cash    £700"
              ]
        let (_, rPartial) = Lib.extractJournalPortfolio defaultOptions jPartialSell
        case Calc.approximateSpinOffs rPartial of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right (warns, _) ->
            assertEqual "Emits 1 warning when parent had disposals before and after spin-off" 1 (length warns),
      testCase "Historical GBP @ trade cost does not shadow newer 2-hop USD P directives on spin-off" $ do
        -- Regression test: journalPriceOracle True would infer a 1-hop GE -> £10 price from the
        -- 2021 pre-consolidation GBP purchase and prefer that shorter path over 2023 2-hop USD
        -- P directives (GE -> $80 -> £64 and GEHC -> $60 -> £48).
        jTwoHop <-
          readJournal'' $
            T.unlines
              [ "2021-02-04 Pre-consolidation GBP purchase",
                "  assets:broker  80 GE @ £10",
                "  assets:cash   -£800",
                "",
                "2021-08-02 1:8 consolidation",
                "  assets:broker  -70 GE =* 10 GE",
                "  equity:splits",
                "",
                "P 2023-01-04 $ £0.80",
                "P 2023-01-04 GE $75",
                "P 2023-01-04 GEHC $50",
                "",
                "2023-01-04 GEHC spin-off  ; spinoff: GE",
                "  assets:broker  5 GEHC =* 5 GEHC",
                "  equity:splits"
              ]
        -- 2023 USD P directives in GBP: GE = £60 (10 * £60 = £600, 75%), GEHC = £40 (5 * £40 = £200, 25%)
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions jTwoHop
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {..} ->
            assertEqual
              "Uses 2023 2-hop USD P directives (£600 GE / £200 GEHC), not stale 2021 @ £10"
              [ ("GE", Calc.S104Pool 10 600),
                ("GEHC", Calc.S104Pool 5 200)
              ]
              pcrFinalPools
    ]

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
      testExactGrossAmountRepeatingDecimal,
      testTextOutputScaffold,
      testAccountQueryFiltering,
      testMultiCommodity,
      testSpinOffs,
      testSellTransaction,
      testSplitTransaction,
      testLedgerFileEnvVar,
      testDefaultJournalFile,
      testDebugOutput,
      testSplitTransactionOutput,
      testStampDutyTransaction,
      testFxTransaction,
      testVestTransaction,
      testSaleWithTotalCost,
      testNegativePriceSale,
      testCgtCalcSplitOutput,
      testCgtCalcBuyAsTransfer,
      testCgtCalcTransferFullPrecision,
      testCgtCalcSellAsProceeds,
      testGallowayCgtCalcBuy,
      testGallowayCgtCalcSell,
      testGallowayCgtCalcSplit,
      testQuantityFormatting,
      testQuantityModifiers,
      testCalcCoreTypes,
      testCalcS104Pool,
      testCalcSameDay,
      testCalcBedAndBreakfast,
      testHmrcFixtureOutput
    ]
