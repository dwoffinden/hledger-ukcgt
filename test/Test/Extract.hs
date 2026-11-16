{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.Extract (testExtract) where

import Data.IORef (readIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (fromGregorian)
import Hledger.Data.Amount (mixedAmount)
import Hledger.Data.Journal (addTransaction, nulljournal)
import Hledger.Data.Types
  ( Amount (acost),
    AmountCost (..),
    Journal (..),
    Posting (pamount),
  )
import Hledger.Data.Valuation (journalPriceOracle)
import Hledger.Read (readJournal'')
import Hledger.Ukcgt (CgtRow (..))
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import System.Environment (setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Helpers
  ( a,
    assertApproxEqual,
    defaultOptions,
    p,
    price,
    t,
    withHomeDirectory,
    withMockedOutput,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

testBuyTransaction :: TestTree
testBuyTransaction = testCase "Correctly identifies a Buy and creates a TradeRow" $ do
  let buyTxn =
        t
          (fromGregorian 2023 1 10)
          "Stock purchase"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "expenses:fees" 5 "£",
            p "assets:bank" (-105) "£"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = "GOOG"
      opts = defaultOptions {Lib.commodities = [comm]}
      (finalBals, rows) = Lib.processTxn oracle opts (Map.empty, []) buyTxn

  assertEqual "Final balance should be 10" 10 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {trType, trQty, trPrice, trGrossAmount, trExpenses, trTax, trBalance}] -> do
      assertEqual "Transaction type is Buy" Lib.Buy trType
      assertEqual "Quantity is correct" 10 trQty
      assertApproxEqual "Unit price is correct (10)" 10 trPrice 0.0001
      assertEqual "Gross amount is exact (100)" 100 trGrossAmount
      assertEqual "Total fees are correct" 5 trExpenses
      assertEqual "Total tax is correct" 0 trTax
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
    [TradeRow {trGrossAmount}] ->
      assertEqual "Exact gross amount preserved without division rounding" 200000 trGrossAmount
    _ -> assertFailure $ "Expected one TradeRow, got " ++ show (length rows)

testSellTransaction :: TestTree
testSellTransaction = testCase "Correctly identifies a Sell and creates a TradeRow" $ do
  let sellTxn =
        t
          (fromGregorian 2023 2 15)
          "Stock sale"
          [ p "assets:broker:GOOG" (-5) "GOOG",
            p "assets:bank" 75 "£"
          ]
      journal = addTransaction sellTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = "GOOG"
      opts = defaultOptions {Lib.commodities = [comm]}
      (finalBals, rows) = Lib.processTxn oracle opts (Map.singleton comm 10, []) sellTxn

  assertEqual "Final balance should be 5" 5 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {trType, trQty, trPrice, trExpenses, trTax, trBalance}] -> do
      assertEqual "Transaction type is Sell" Lib.Sell trType
      assertEqual "Quantity sold is 5" 5 trQty
      assertApproxEqual "Unit price is correct (15.00)" 15.00 trPrice 0.0001
      assertEqual "Total fees are correct" 0 trExpenses
      assertEqual "Total tax is correct" 0 trTax
      assertEqual "Balance is correct" 5 trBalance
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testSplitTransaction :: TestTree
testSplitTransaction = testCase "Correctly identifies a Split and creates a RestructuringRow" $ do
  let splitTxn =
        t
          (fromGregorian 2023 3 1)
          "2-for-1 Split"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "equity:splits" (-10) "GOOG"
          ]
      journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal
      comm = "GOOG"
      opts = defaultOptions {Lib.commodities = [comm]}
      (finalBals, rows) = Lib.processTxn oracle opts (Map.singleton comm 10, []) splitTxn

  assertEqual "Final balance should be 20" 20 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [RestructuringRow {rrOldQty, rrNewQty}] -> do
      assertEqual "Old Qty is 10" 10 rrOldQty
      assertEqual "New Qty is 20" 20 rrNewQty
    _ -> assertFailure $ "Expected exactly one RestructuringRow, but got " ++ show (length rows)

testStampDutyTransaction :: TestTree
testStampDutyTransaction = testCase "Correctly identifies a Buy with Stamp Duty" $ do
  let stampDutyTxn =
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
      comm = "GOOG"
      opts = defaultOptions {Lib.commodities = [comm]}
      (finalBals, rows) = Lib.processTxn oracle opts (Map.empty, []) stampDutyTxn

  assertEqual "Final balance should be 10" 10 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {trType, trQty, trPrice, trExpenses, trTax, trBalance}] -> do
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
  withSystemTempDirectory "test-default-journal" $ \tmpDir ->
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
        (T.unlines ["SELL\t20/02/2025\tMSFT\t10.0000\t200.00000000\t2.0000\t0.0000"])
        (T.unlines output)

testFxTransaction :: TestTree
testFxTransaction = testCase "Correctly converts currency for a sale" $ do
  let fxTxn =
        t
          (fromGregorian 2025 9 25)
          "Sell GOOG"
          [ p "assets:broker:GOOG" (-10) "GOOG",
            p "assets:broker:cash" 1000 "$"
          ]
      journal =
        nulljournal
          { jtxns = [fxTxn],
            jpricedirectives = [price (fromGregorian 2025 9 25) "$" "£" 0.8]
          }
      oracle = journalPriceOracle False journal
      comm = "GOOG"
      opts = defaultOptions {Lib.commodities = [comm]}
      (finalBals, rows) = Lib.processTxn oracle opts (Map.singleton comm 10, []) fxTxn

  assertEqual "Final balance should be 0" 0 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {trType, trQty, trPrice, trExpenses, trTax, trBalance}] -> do
      assertEqual "Transaction type is Sell" Lib.Sell trType
      assertEqual "Quantity sold is correct" 10 trQty
      assertApproxEqual "Unit price is correct (80.00)" 80.00 trPrice 0.0001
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
            jpricedirectives = [price (fromGregorian 2020 6 25) "GOOG" "£" 1150]
          }
      oracle = journalPriceOracle False journal
      comm = "GOOG"
      opts = defaultOptions {Lib.commodities = [comm]}
      (finalBals, rows) = Lib.processTxn oracle opts (Map.empty, []) vestTxn

  assertEqual "Final balance should be 2.121" 2.121 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {trType, trQty, trPrice, trExpenses, trTax, trBalance, trNotes}] -> do
      assertEqual "Transaction type is Buy" Lib.Buy trType
      assertEqual "Quantity is correct" 2.121 trQty
      assertApproxEqual "Unit price is correct (market price)" 1150.0 trPrice 0.0001
      assertEqual "Total fees are correct" 0 trExpenses
      assertEqual "Total tax is correct" 0 trTax
      assertEqual "Balance is correct" 2.121 trBalance
      assertEqual "Preserves transaction description on vest" "Vest @ $1,431.97" trNotes
    _ -> assertFailure $ "Expected exactly one TradeRow for Vest, but got " ++ show (length rows)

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
    [TradeRow {trGrossAmount = g1}, TradeRow {trGrossAmount = g2}] -> do
      assertEqual "Capitalized Income:GSU uses P market price (£280)" 280 g1
      assertEqual "Multi-tranche @ postings sum explicit costs (£750)" 750 g2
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
            jpricedirectives = [price (fromGregorian 2020 8 3) "$" "£" 0.8]
          }
      oracle = journalPriceOracle False journal
      comm = "GOOG"
      opts = defaultOptions {Lib.commodities = [comm]}
      (finalBals, rows) = Lib.processTxn oracle opts (Map.singleton comm 10, []) saleTxn

  assertEqual "Final balance should be 4.879" 4.879 (Map.findWithDefault 0 comm finalBals)
  case rows of
    [TradeRow {trType, trQty, trPrice, trExpenses, trTax, trBalance}] -> do
      assertEqual "Transaction type is Sell" Lib.Sell trType
      assertEqual "Quantity is correct" 5.121 trQty
      assertApproxEqual "Unit price is correct" 1176.0 trPrice 0.01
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
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"]}
      (_, rows) = Lib.processTxn oracle opts (Map.singleton "GOOG" 21.326, []) saleTxn
      linesOut = concatMap (Lib.rowToLine Lib.OutputWebCgtCalculator) rows
      sellLine = find (T.isPrefixOf "SELL") linesOut
  case sellLine of
    Nothing -> assertFailure $ "Could not find SELL line in output:\n" ++ T.unpack (T.unlines linesOut)
    Just line -> do
      let parts = T.splitOn "\t" line
          priceStr = parts !! 4
          priceVal = read (T.unpack priceStr) :: Double
      assertBool "Price should be positive" (priceVal > 0)
      assertApproxEqual "Price should be correct" 260.3361 priceVal 0.0001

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

testMultiCommodityDiscovery :: TestTree
testMultiCommodityDiscovery =
  testGroup
    "Multi-commodity discovery & fee apportionment"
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
        assertEqual
          "Auto-discovered sorted non-currency GIA tickers"
          ["GOOG", "MSFT"]
          (Lib.resolveCommodities defaultOptions journal)
        assertEqual
          "Explicit -c overrides ISO-4217 currency exclusion"
          ["COP", "GOOG"]
          (Lib.resolveCommodities (defaultOptions {Lib.commodities = ["COP", "GOOG"]}) journal),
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
          [TradeRow {trType = t1, trCommodity = c1, trExpenses = e1}, TradeRow {trType = t2, trCommodity = c2, trExpenses = e2}] -> do
            assertEqual "First leg is Sell TOKENG" (Lib.Sell, "TOKENG") (t1, c1)
            assertEqual "Second leg is Buy TOKENH" (Lib.Buy, "TOKENH") (t2, c2)
            assertEqual "Total fees across both legs equals £10 (not £20)" 10 (e1 + e2)
            assertEqual "Equal-value legs each get £5 fee" (5, 5) (e1, e2)
          other -> assertFailure $ "Expected 2 TradeRows, got " ++ show (length other)
    ]

testExtract :: TestTree
testExtract =
  testGroup
    "Journal extraction & account filtering"
    [ testBuyTransaction,
      testExactGrossAmountRepeatingDecimal,
      testSellTransaction,
      testSplitTransaction,
      testStampDutyTransaction,
      testLedgerFileEnvVar,
      testDefaultJournalFile,
      testFxTransaction,
      testVestTransaction,
      testSaleWithTotalCost,
      testNegativePriceSale,
      testAccountQueryFiltering,
      testMultiCommodityDiscovery
    ]
