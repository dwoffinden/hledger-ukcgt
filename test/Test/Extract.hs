{-# LANGUAGE CPP #-}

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
    Posting (pamount, ptags),
  )
import Hledger.Data.Valuation (journalPriceOracle)
import Hledger.Read (readJournal'')
import Hledger.Ukcgt (CgtRow (..))
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import Hledger.Ukcgt.Types (Market (..), mkIsin)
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
    [Trade tr] -> do
      assertEqual "Transaction type is Buy" Lib.Buy tr.tradeType
      assertEqual "Quantity is correct" 10 tr.qty
      assertApproxEqual "Unit price is correct (10)" 10 tr.price 0.0001
      assertEqual "Gross amount is exact (100)" 100 tr.grossAmount
      assertEqual "Total fees are correct" 5 tr.expenses
      assertEqual "Total tax is correct" 0 tr.tax
      assertEqual "Balance is correct" 10 tr.balance
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testExactGrossAmountRepeatingDecimal :: TestTree
testExactGrossAmountRepeatingDecimal = testCase "Preserves exact grossAmount for @@ total cost with repeating decimal price" $ do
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
    [Trade tr] ->
      assertEqual "Exact gross amount preserved without division rounding" 200000 tr.grossAmount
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
    [Trade tr] -> do
      assertEqual "Transaction type is Sell" Lib.Sell tr.tradeType
      assertEqual "Quantity sold is 5" 5 tr.qty
      assertApproxEqual "Unit price is correct (15.00)" 15.00 tr.price 0.0001
      assertEqual "Total fees are correct" 0 tr.expenses
      assertEqual "Total tax is correct" 0 tr.tax
      assertEqual "Balance is correct" 5 tr.balance
    _ -> assertFailure $ "Expected exactly one TradeRow, but got " ++ show (length rows)

testSellInferredCostWithFees :: TestTree
testSellInferredCostWithFees = testCase "Reconstructs gross proceeds on a Sell without @/@@ when fees are broken out" $ do
  journal <-
    readJournal'' $
      T.unlines
        [ "2024-08-15 Market sell AAPL with FX fee (inferred cost)",
          "  assets:broker:t212        -5 AAPL",
          "  assets:broker:t212        £998.50",
          "  expenses:fees:t212        £1.50"
        ]
  case Lib.extractJournalRows (defaultOptions {Lib.commodities = ["AAPL"]}) journal of
    [Trade tr] -> do
      assertEqual "Transaction type is Sell" Lib.Sell tr.tradeType
      assertEqual "Quantity sold is 5" 5 tr.qty
      assertEqual "Gross proceeds reconstructed as net cash + fee (£1,000)" 1000 tr.grossAmount
      assertApproxEqual "Unit price is £200" 200 tr.price 0.0001
      assertEqual "Fees are £1.50" 1.50 tr.expenses
      assertEqual "Tax is £0" 0 tr.tax
    other -> assertFailure $ "Expected 1 TradeRow, got " ++ show (length other)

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
    [Restructuring rr] -> do
      assertEqual "Old Qty is 10" 10 rr.oldQty
      assertEqual "New Qty is 20" 20 rr.newQty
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
    [Trade tr] -> do
      assertEqual "Transaction type is Buy" Lib.Buy tr.tradeType
      assertEqual "Quantity is correct" 10 tr.qty
      assertApproxEqual "Unit price is correct (10)" 10 tr.price 0.0001
      assertEqual "Total fees are correct" 5 tr.expenses
      assertEqual "Total tax is correct" 0.25 tr.tax
      assertEqual "Balance is correct" 10 tr.balance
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
            [ "BUY\t15/01/2025\tGOOG\t1\t10.00000000\t0.5000\t0.0000"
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
        (T.unlines ["SELL\t20/02/2025\tMSFT\t10\t200.00000000\t2.0000\t0.0000"])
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
    [Trade tr] -> do
      assertEqual "Transaction type is Sell" Lib.Sell tr.tradeType
      assertEqual "Quantity sold is correct" 10 tr.qty
      assertApproxEqual "Unit price is correct (80.00)" 80.00 tr.price 0.0001
      assertEqual "Total fees are correct" 0 tr.expenses
      assertEqual "Total tax is correct" 0 tr.tax
      assertEqual "Balance is correct" 0 tr.balance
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
    [Trade tr] -> do
      assertEqual "Transaction type is Buy" Lib.Buy tr.tradeType
      assertEqual "Quantity is correct" 2.121 tr.qty
      assertApproxEqual "Unit price is correct (market price)" 1150.0 tr.price 0.0001
      assertEqual "Total fees are correct" 0 tr.expenses
      assertEqual "Total tax is correct" 0 tr.tax
      assertEqual "Balance is correct" 2.121 tr.balance
      assertEqual "Preserves transaction description on vest" "Vest @ $1,431.97" tr.notes
    _ -> assertFailure $ "Expected exactly one TradeRow for Vest, but got " ++ show (length rows)

  jMulti <-
    readJournal'' $
      T.unlines
        [ "P 2024-06-25 GOOG £140",
          "P 2024-05-02 \"BRK.B\" £320",
          "",
          "2024-05-02 Free promotional share with explicit £0 cost basis",
          "  assets:broker      1 \"BRK.B\" @@ £0.00",
          "  income:referrals   £0.00",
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
  case Lib.extractJournalRows (defaultOptions {Lib.commodities = ["BRK.B", "GOOG"]}) jMulti of
    [Trade r0, Trade r1, Trade r2] -> do
      assertEqual "Explicit @@ £0.00 referral share keeps £0 cost despite P directive" 0 r0.grossAmount
      assertEqual "Capitalized Income:GSU uses P market price (£280)" 280 r1.grossAmount
      assertEqual "Multi-tranche @ postings sum explicit costs (£750)" 750 r2.grossAmount
    other -> assertFailure $ "Expected 3 TradeRows, got " ++ show (length other)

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
    [Trade tr] -> do
      assertEqual "Transaction type is Sell" Lib.Sell tr.tradeType
      assertEqual "Quantity is correct" 5.121 tr.qty
      assertApproxEqual "Unit price is correct" 1176.0 tr.price 0.01
      assertApproxEqual "Total fees are correct" 0.128 tr.expenses 0.0001
      assertEqual "Total tax is correct" 0 tr.tax
      assertEqual "Balance is correct" 4.879 tr.balance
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
            assertEqual "Final S104 pool has 10 GOOG" 10 report.finalPool.qty,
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
    [ testCase "isCurrencyCommodity excludes hledger currencies/symbols/pence while keeping equity, bullion & crypto tickers" $ do
        mapM_
          (\curr -> assertBool ("Expected currency: " ++ T.unpack curr) (Lib.isCurrencyCommodity "£" curr))
          ["£", "$", "€", "¥", "US$", "HK$", "₹", "GBP", "gbp", "GBp", "GBX", "USD", "EUR", "CHF", "JPY", "PLN", "COP", "ALL", "GGP", "JEP", "IMP", "kr", "zł", "Kč", "lei", "Ft"]
        mapM_
          (\ticker -> assertBool ("Expected non-currency ticker: " ++ T.unpack ticker) (not (Lib.isCurrencyCommodity "£" ticker)))
          ["AZN", "GOOG", "MSFT", "AAPL", "TOKENG", "TOKENH", "XAU", "XAG", "V", "L", "P", "Q", "R", "S", "MT", "RM", "KM"],
      testCase "Auto-discovers non-currency commodities in matched accounts and respects explicit -c overrides" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "commodity 1,000.00 ALL  ; isin: US0200021014, market: US",
                "",
                "2024-05-01 Multi-currency & multi-stock journal",
                "  assets:broker:gia      10 ALL @ £100",
                "  assets:broker:gia      10 AZN @ £100",
                "  assets:broker:gia      10 GOOG @ $150",
                "  assets:broker:gia      20 MSFT @ £300",
                "  assets:broker:gia       5 COP @ $100",
                "  assets:vanguard:ISA    50 NVDA @ £100",
                "  assets:broker:cash  -2000 $",
                "  assets:broker:cash  -8000 GBP",
                "  assets:broker:cash   -500 EUR",
                "  equity:opening"
              ]
        assertEqual
          "Auto-discovered sorted GIA tickers include AZN (always) and isin/market-tagged ALL while excluding untagged COP"
          ["ALL", "AZN", "GOOG", "MSFT"]
          (Lib.resolveCommodities defaultOptions journal)
        assertEqual
          "Explicit -c overrides ISO-4217 currency exclusion"
          ["COP", "GOOG"]
          (Lib.resolveCommodities (defaultOptions {Lib.commodities = ["COP", "GOOG"]}) journal),
      testCase "Coalesces same-day two-row equity:splits close/open pairs into one RestructuringRow" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "2024-05-10 Buy NVDA",
                "  assets:broker      2 NVDA @@ £1440",
                "  assets:cash       -£1440",
                "",
                "2024-06-10 Stock split close NVDA",
                "  assets:broker     -2 NVDA",
                "  equity:splits      2 NVDA",
                "",
                "2024-06-10 Stock split open NVDA",
                "  assets:broker     20 NVDA",
                "  equity:splits    -20 NVDA"
              ]
        case Lib.extractJournalRows (defaultOptions {Lib.commodities = ["NVDA"]}) journal of
          [Trade _, Restructuring rr] -> do
            assertEqual "Coalesced oldQty is 2" 2 rr.oldQty
            assertEqual "Coalesced newQty is 20" 20 rr.newQty
          other -> assertFailure $ "Expected 1 Trade and 1 coalesced Restructuring, got " ++ show other,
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
          [Trade r1, Trade r2] -> do
            assertEqual "First leg is Sell TOKENG" (Lib.Sell, "TOKENG") (r1.tradeType, r1.commodity)
            assertEqual "Second leg is Buy TOKENH" (Lib.Buy, "TOKENH") (r2.tradeType, r2.commodity)
            assertEqual "Total fees across both legs equals £10 (not £20)" 10 (r1.expenses + r2.expenses)
            assertEqual "Equal-value legs each get £5 fee" (5, 5) (r1.expenses, r2.expenses)
          other -> assertFailure $ "Expected 2 TradeRows, got " ++ show (length other),
      testCase "extractCommodityMeta reads case-insensitive isin/market tags from commodity directives" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "commodity 1,000. WLDS  ; isin: ie00bf4rfh31, market: lse",
                "commodity 1,000.00 VANGMSI",
                "  ; Global Small-Cap Index Fund - Income",
                "  ; ISIN: IE00B3X1LS57",
                "commodity 1,000.000 \"BT.A\"",
                "  ; ISIN: GB0030913577",
                "  ; Market: LSE",
                "commodity 1,000.000 GOOG  ; market: us",
                "commodity 1,000.000 SAP  ; isin: DE0007164600, market: XETRA",
                "commodity 1,000. ACME",
                "  ; Unlisted private shares"
              ]
        let meta = Lib.extractCommodityMeta journal
        assertEqual
          "Extracts normalized ISIN and market tags while omitting untagged commodities"
          ( Map.fromList
              [ ("WLDS", Lib.CommodityMeta {Lib.isin = mkIsin "IE00BF4RFH31", Lib.market = Just MarketLse}),
                ("VANGMSI", Lib.CommodityMeta {Lib.isin = mkIsin "IE00B3X1LS57", Lib.market = Nothing}),
                ("BT.A", Lib.CommodityMeta {Lib.isin = mkIsin "GB0030913577", Lib.market = Just MarketLse}),
                ("GOOG", Lib.CommodityMeta {Lib.isin = Nothing, Lib.market = Just MarketUs}),
                ("SAP", Lib.CommodityMeta {Lib.isin = mkIsin "DE0007164600", Lib.market = Just (MarketOther "XETRA")})
              ]
          )
          meta,
      testCase "Excludes type: G realised capital-gain postings from unpriced disposal balancing legs" $ do
        let sellTxn =
              t
                (fromGregorian 2025 6 1)
                "Sell AAPL with type: G gain leg and no @ price"
                [ p "assets:broker" (-5) "AAPL",
                  p "assets:cash" 450 "£",
                  (p "revenue:gains" (-200) "£") {ptags = [("type", "G")]}
                ]
            journal = addTransaction sellTxn nulljournal
            oracle = journalPriceOracle False journal
            (_, rows) = Lib.processTxn oracle defaultOptions (Map.singleton "AAPL" 10, []) sellTxn
        case rows of
          [Trade sellRow] -> do
            assertEqual "Sell grossAmount is £450 (not £450 - £200 = £250)" 450 sellRow.grossAmount
            assertEqual "Sell unit price is £90" 90 sellRow.price
          other -> assertFailure $ "Expected 1 TradeRow, got " ++ show other
    ]

extraHledger2Tests :: [TestTree]
#if MIN_VERSION_hledger_lib(2,0,0)
extraHledger2Tests =
  [ testCase "hledger 2 lot syntax: falls back to {...} acostbasis on opening lots and handles inferred revenue:gains" $ do
      journal <-
        readJournal'' $
          T.unlines
            [ "commodity AAPL  ; lots:",
              "account revenue:gains  ; type: G",
              "",
              "2025-01-01 Opening lot with {...} cost basis only",
              "  assets:broker              10 AAPL {£50}",
              "  equity:opening-balances",
              "",
              "2025-06-01 Sell lot with {...} selector and inferred revenue:gains",
              "  assets:broker    -5 AAPL {£50} @ £90",
              "  assets:cash     £450",
              "  revenue:gains"
            ]
      let rows = Lib.extractJournalRows defaultOptions journal
      case rows of
        [Trade buyRow, Trade sellRow] -> do
          assertEqual "Opening {...} buy grossAmount is £500" 500 buyRow.grossAmount
          assertEqual "Opening {...} buy unit price is £50" 50 buyRow.price
          assertEqual "Disposal extracts £450 proceeds" 450 sellRow.grossAmount
          assertEqual "Disposal unit price is £90" 90 sellRow.price
        other -> assertFailure $ "Expected 2 TradeRows, got " ++ show other
  ]
#else
extraHledger2Tests = []
#endif

testExtract :: TestTree
testExtract =
  testGroup
    "Journal extraction & account filtering"
    ( [ testBuyTransaction,
        testExactGrossAmountRepeatingDecimal,
        testSellTransaction,
        testSellInferredCostWithFees,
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
        ++ extraHledger2Tests
    )
