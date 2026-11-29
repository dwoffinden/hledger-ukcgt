{-# LANGUAGE CPP #-}

module Test.Export (testExport) where

import Control.Concurrent (threadDelay)
import Control.Monad (void)
import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (fromGregorian)
import Hledger.Data.Journal (addTransaction, nulljournal)
import Hledger.Data.Types (Quantity)
import Hledger.Data.Valuation (journalPriceOracle)
import Hledger.Ukcgt (CgtRow (..), SpinOffRow (..), TradeRow (..))
import qualified Hledger.Ukcgt as Lib
import Hledger.Ukcgt.Cli (cliParserInfo, validateExecOptions)
import Hledger.Ukcgt.Export
  ( KapjiExecFiles (..),
    buildKapjiExecArgs,
    formatKapjiCgtCalcLines,
    formatKapjiIsinTranslationCsv,
    formatKapjiSpinOffPricesCsv,
    formatKapjiSpinOffsCsv,
    withPricesInput,
  )
import Hledger.Ukcgt.Types (Market (..), mkIsin)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure)
import System.FilePath (takeFileName)
import System.IO.Temp (withSystemTempDirectory)
import Test.Helpers (defaultOptions, mkRestructuringRow, mkTradeRow, p, t, withMockedOutput)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Printf (printf)
#ifdef USE_FIFO
import System.Process (readProcess)
#else
import qualified Data.Text.IO as TIO
import System.IO (IOMode (ReadMode), hSetEncoding, utf8, withFile)
#endif

#ifdef USE_FIFO
expectedPricesFileName :: FilePath
expectedPricesFileName = "prices.fifo"

readPricesInput :: FilePath -> IO Text
readPricesInput pricesPath = T.pack <$> readProcess "cat" [pricesPath] ""
#else
expectedPricesFileName :: FilePath
expectedPricesFileName = "prices.csv"

readPricesInput :: FilePath -> IO Text
readPricesInput pricesPath =
  withFile pricesPath ReadMode $ \h -> do
    hSetEncoding h utf8
    TIO.hGetContents h
#endif

testSplitTransactionOutput :: TestTree
testSplitTransactionOutput = testCase "Pre-rebases pre-split fractional trades and omits R rows for cgtcalculator.com" $ do
  let preSplitTr =
        TradeRow
          { date = fromGregorian 2022 6 25,
            tradeType = Lib.Buy,
            commodity = "GOOG",
            qty = 1.553,
            price = 1843.25,
            grossAmount = 2862.56725,
            expenses = 0,
            tax = 0,
            balance = 1.553,
            notes = "Pre-split vest"
          }
      preSplitBuy = Trade preSplitTr
      split20 = mkRestructuringRow (fromGregorian 2022 7 18) "GOOG" 1.553 31.06
      postSplitSell =
        Trade
          TradeRow
            { date = fromGregorian 2022 10 14,
              tradeType = Lib.Sell,
              commodity = "GOOG",
              qty = 31.06,
              price = 90,
              grossAmount = 2795.4,
              expenses = 0,
              tax = 0,
              balance = 0,
              notes = "Post-split sale"
            }
      consolidation = mkRestructuringRow (fromGregorian 2023 3 1) "GOOG" 10 1
  assertEqual "RestructuringRow emits no R line" [] (Lib.rowToLine Lib.OutputWebCgtCalculator split20)
  let rebased = Lib.rebaseSplits [preSplitBuy, split20, postSplitSell]
      formatted = concatMap (Lib.rowToLine Lib.OutputWebCgtCalculator) rebased
      expected =
        [ "BUY\t25/06/2022\tGOOG\t31.06000000\t92.16250000\t0.0000\t0.0000",
          "SELL\t14/10/2022\tGOOG\t31.06\t90.00000000\t0.0000\t0.0000"
        ]
  assertEqual "Pre-split fractional buy is rebased to 31.06 post-split shares" expected formatted
  let fineBuy = Trade (preSplitTr {qty = 1.11111, grossAmount = 222.222})
      seqFormatted =
        concatMap
          (Lib.rowToLine Lib.OutputWebCgtCalculator)
          (Lib.rebaseSplits [fineBuy, split20, consolidation])
  assertEqual
    "Sequential split + consolidation rebases with 8dp precision"
    ["BUY\t25/06/2022\tGOOG\t2.22222000\t100.00000000\t0.0000\t0.0000"]
    seqFormatted

testRebaseSplitsMultiCommodity :: TestTree
testRebaseSplitsMultiCommodity = testCase "rebaseSplits tracks split multipliers independently per commodity" $ do
  let d1 = fromGregorian 2022 6 1
      d2 = fromGregorian 2022 7 15
      d3 = fromGregorian 2022 8 1
      rows =
        [ mkTradeRow d1 Lib.Buy "GOOG" 2 4000 0,
          mkTradeRow d1 Lib.Buy "AAPL" 3 1200 0,
          mkTradeRow d1 Lib.Buy "MSFT" 5 1000 0,
          mkRestructuringRow d2 "GOOG" 2 40,
          mkRestructuringRow d3 "AAPL" 3 12
        ]
      rebased = Lib.rebaseSplits rows
  assertEqual
    "GOOG->40, AAPL->12, MSFT->5 (unsplit)"
    [("GOOG", 40), ("AAPL", 12), ("MSFT", 5)]
    [(tr.commodity, tr.qty) | Trade tr <- rebased]

testCgtCalcBuyAsTransfer :: TestTree
testCgtCalcBuyAsTransfer = testCase "Correctly formats a Buy as TRANSFER for cgt-calc" $ do
  let buyTxn =
        t
          (fromGregorian 2023 1 10)
          "Stock purchase"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "assets:bank" (-100) "GBP"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"], Lib.targetCurrency = "GBP", Lib.outputFormat = Lib.OutputKapjiCgtCalc}
      (_, rows) = Lib.processTxn oracle opts (Map.empty, []) buyTxn
  output <- case rows of
    [row] -> pure $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  let expectedOutput =
        T.unlines
          [ "2023-01-10,TRANSFER,,1,100,0.00,GBP",
            "2023-01-10,BUY,GOOG,10,10.00000000,0.0000,GBP"
          ]
  assertEqual "cgt-calc Buy with cash transfer output format is correct" expectedOutput output

testCgtCalcTransferFullPrecision :: TestTree
testCgtCalcTransferFullPrecision = testCase "Preserves 11-dp product in cgt-calc TRANSFER for fractional qty * 8-dp price" $ do
  let buyTxn =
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
    [row] -> pure $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  let expectedOutput =
        T.unlines
          [ "2017-03-25,TRANSFER,,1,1045.0726100808,0.00,GBP",
            "2017-03-25,BUY,GOOG,1.59,657.27837112,0.0000,GBP"
          ]
  assertEqual "cgt-calc TRANSFER preserves full 11-dp product" expectedOutput output

  let satoshiRow =
        Trade
          TradeRow
            { date = fromGregorian 2024 3 10,
              tradeType = Lib.Buy,
              commodity = "BTC",
              qty = 0.00012345,
              price = 50000,
              grossAmount = 6.1725,
              expenses = 0,
              tax = 0,
              balance = 0.00012345,
              notes = "Micro BTC buy"
            }
  assertEqual
    "cgt-calc preserves 8-dp fractional crypto quantity and normalizes $ to USD"
    [ "2024-03-10,TRANSFER,,1,6.1725,0.00,USD",
      "2024-03-10,BUY,BTC,0.00012345,50000.00000000,0.0000,USD"
    ]
    (Lib.rowToLineWithCurrency "$" Lib.OutputKapjiCgtCalc satoshiRow)

testCgtCalcSellAsProceeds :: TestTree
testCgtCalcSellAsProceeds = testCase "Correctly formats a Sell with cash transfer for cgt-calc" $ do
  let sellTxn =
        t
          (fromGregorian 2023 2 15)
          "Stock sale"
          [ p "assets:broker:GOOG" (-5) "GOOG",
            p "assets:bank" 75 "GBP"
          ]
      journal = addTransaction sellTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"], Lib.targetCurrency = "GBP", Lib.outputFormat = Lib.OutputKapjiCgtCalc}
      (_, rows) = Lib.processTxn oracle opts (Map.singleton "GOOG" 10, []) sellTxn
  output <- case rows of
    [row] -> pure $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  let expectedOutput =
        T.unlines
          [ "2023-02-15,SELL,GOOG,5,15.00000000,0.0000,GBP",
            "2023-02-15,TRANSFER,,1,-75,0.00,GBP"
          ]
  assertEqual "cgt-calc Sell with cash transfer output format is correct" expectedOutput output

testCgtCalcSplitOutput :: TestTree
testCgtCalcSplitOutput = testCase "Correctly formats a Split transaction for cgt-calc (uses quantity change)" $ do
  let splitTxn =
        t
          (fromGregorian 2023 3 1)
          "2-for-1 Split"
          [ p "assets:broker:GOOG" 100 "GOOG",
            p "equity:splits" (-100) "GOOG"
          ]
      journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"], Lib.targetCurrency = "GBP", Lib.outputFormat = Lib.OutputKapjiCgtCalc}
      (_, rows) = Lib.processTxn oracle opts (Map.singleton "GOOG" 100, []) splitTxn
  output <- case rows of
    [row] -> pure $ T.unlines $ Lib.rowToLine Lib.OutputKapjiCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  let expectedOutput = T.unlines ["2023-03-01,STOCK_SPLIT,GOOG,100.000000,0.00,0.00,GBP"]
  assertEqual "cgt-calc Split transaction output format is correct" expectedOutput output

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
  assertBool "Output should contain TradeRow representation" (T.isInfixOf "TradeRow" outputStr)
  assertBool "Output should contain balance field" (T.isInfixOf "balance =" outputStr)

testGallowayCgtCalcBuy :: TestTree
testGallowayCgtCalcBuy = testCase "Correctly formats a Buy for mattjgalloway cgtcalc" $ do
  let buyTxn =
        t
          (fromGregorian 2023 1 10)
          "Stock purchase"
          [ p "assets:broker:GOOG" 10 "GOOG",
            p "expenses:fees" 5 "GBP",
            p "assets:bank" (-105) "GBP"
          ]
      journal = addTransaction buyTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"], Lib.targetCurrency = "GBP", Lib.outputFormat = Lib.OutputGallowayCgtCalc}
      (_, rows) = Lib.processTxn oracle opts (Map.empty, []) buyTxn
  output <- case rows of
    [row] -> pure $ T.unlines $ Lib.rowToLine Lib.OutputGallowayCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  assertEqual "cgtcalc Buy output format is correct" (T.unlines ["BUY 10/01/2023 GOOG 10 10.00000000 5.0000"]) output

testGallowayCgtCalcSell :: TestTree
testGallowayCgtCalcSell = testCase "Correctly formats a Sell for mattjgalloway cgtcalc" $ do
  let sellTxn =
        t
          (fromGregorian 2023 2 15)
          "Stock sale"
          [ p "assets:broker:GOOG" (-5) "GOOG",
            p "assets:bank" 75 "GBP"
          ]
      journal = addTransaction sellTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"], Lib.targetCurrency = "GBP", Lib.outputFormat = Lib.OutputGallowayCgtCalc}
      (_, rows) = Lib.processTxn oracle opts (Map.singleton "GOOG" 10, []) sellTxn
  output <- case rows of
    [row] -> pure $ T.unlines $ Lib.rowToLine Lib.OutputGallowayCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  assertEqual "cgtcalc Sell output format is correct" (T.unlines ["SELL 15/02/2023 GOOG 5 15.00000000 0.0000"]) output

testGallowayCgtCalcSub4DpQty :: TestTree
testGallowayCgtCalcSub4DpQty = testCase "Preserves sub-4dp crypto quantities in cgtcalc so small fees never round to 0.0000" $ do
  let feeRow =
        Lib.Trade
          Lib.TradeRow
            { Lib.date = fromGregorian 2021 2 18,
              Lib.tradeType = Lib.Sell,
              Lib.commodity = "XLM",
              Lib.qty = 0.00001,
              Lib.price = 0.36,
              Lib.grossAmount = 0.0000036,
              Lib.expenses = 0,
              Lib.tax = 0,
              Lib.balance = 0,
              Lib.notes = "Stellar network fee"
            }
  assertEqual
    "Sub-4dp quantity preserves significant digits beyond 4dp"
    ["SELL 18/02/2021 XLM 0.00001 0.36000000 0.0000"]
    (Lib.rowToLine Lib.OutputGallowayCgtCalc feeRow)

testGallowayCgtCalcSplit :: TestTree
testGallowayCgtCalcSplit = testCase "Correctly formats a Split for mattjgalloway cgtcalc" $ do
  let splitTxn =
        t
          (fromGregorian 2023 3 1)
          "2-for-1 Split"
          [ p "assets:broker:GOOG" 100 "GOOG",
            p "equity:splits" (-100) "GOOG"
          ]
      journal = addTransaction splitTxn nulljournal
      oracle = journalPriceOracle False journal
      opts = defaultOptions {Lib.commodities = ["GOOG"], Lib.targetCurrency = "GBP", Lib.outputFormat = Lib.OutputGallowayCgtCalc}
      (_, rows) = Lib.processTxn oracle opts (Map.singleton "GOOG" 100, []) splitTxn
  output <- case rows of
    [row] -> pure $ T.unlines $ Lib.rowToLine Lib.OutputGallowayCgtCalc row
    _ -> assertFailure $ "expected one row, but got " ++ show (length rows)
  assertEqual "cgtcalc Split output format is correct" (T.unlines ["SPLIT 01/03/2023 GOOG 2.000000"]) output

testQuantityFormatting :: TestTree
testQuantityFormatting =
  testGroup
    "Quantity printf formatting"
    [ testCase "Normal value" $
        assertEqual "Formats normal values correctly" "123.4567" (printf "%.4f" (123.4567 :: Quantity) :: String),
      testCase "Very small value" $
        assertEqual "Formats small values without loss" "0.00000001" (printf "%.8f" (0.00000001 :: Quantity) :: String),
      testCase "Very large value" $
        assertEqual "Formats large values correctly" "123456789.0123" (printf "%.4f" (123456789.0123 :: Quantity) :: String),
      testCase "Many decimal places" $
        assertEqual "Formats many decimal places" "0.12345678" (printf "%.8f" (0.12345678 :: Quantity) :: String),
      testCase "Extreme decimal places (precision loss check)" $
        assertEqual
          "Formats 20 decimal places (no loss expected)"
          "0.12345678901234567890"
          (printf "%.20f" (0.12345678901234567890 :: Quantity) :: String),
      testCase "No precision specified" $
        assertEqual "Uses inherent precision when none specified" "123.456" (printf "%f" (123.456 :: Quantity) :: String),
      testCase "Exponential format (%e)" $
        assertEqual "Formats with %e" "1.23456e2" (printf "%e" (123.456 :: Quantity) :: String),
      testCase "Uppercase exponential format (%E) with precision" $
        assertEqual "Formats with %.2E" "1.23E2" (printf "%.2E" (123.456 :: Quantity) :: String),
      testCase "Exponential format for small value" $
        assertEqual "Formats small value with %.3e" "1.250e-4" (printf "%.3e" (0.000125 :: Quantity) :: String),
      testCase "Exponential format for negative value with modifiers" $
        assertEqual "Formats negative value with %+012.2e" "-000001.23e2" (printf "%+012.2e" ((-123.456) :: Quantity) :: String),
      testCase "Exponential format extreme decimal places (precision loss check)" $
        assertEqual
          "Formats 20 decimal places in exponential format without precision loss"
          "1.23456789012345678901e-1"
          (printf "%.20e" (0.123456789012345678901 :: Quantity) :: String),
      testCase "Exponential format rounding rollover (9.99 -> 1.0e1)" $
        assertEqual "Handles rounding rollover to next power of 10" "1.0e1" (printf "%.1e" (9.99 :: Quantity) :: String),
      testCase "Exponential format zero" $
        assertEqual "Formats zero in exponential format" "0.00e0" (printf "%.2e" (0 :: Quantity) :: String)
    ]

testQuantityModifiers :: TestTree
testQuantityModifiers =
  testGroup
    "Quantity printf modifiers"
    [ testCase "Zero padding and sign" $
        assertEqual "Formats with %+010.2f" "+000123.46" (printf "%+010.2f" (123.456 :: Quantity) :: String),
      testCase "Negative with zero padding" $
        assertEqual "Formats negative with %010.2f" "-000123.46" (printf "%010.2f" ((-123.456) :: Quantity) :: String),
      testCase "Left adjustment" $
        assertEqual "Formats with %-10.2f" "123.46    " (printf "%-10.2f" (123.456 :: Quantity) :: String),
      testCase "Space sign" $
        assertEqual "Formats with % .2f" " 123.46" (printf "% .2f" (123.456 :: Quantity) :: String)
    ]

assertFixtureFormat :: String -> FilePath -> Text -> Lib.OutputFormat -> [Text] -> TestTree
assertFixtureFormat label path comm fmt expected =
  testCase label $ do
    let opts =
          defaultOptions
            { Lib.journalFile = Just path,
              Lib.commodities = [comm],
              Lib.outputFormat = fmt
            }
    (outputRef, ()) <- withMockedOutput $ \mockPutStrLn -> Lib.runApp mockPutStrLn opts
    output <- readIORef outputRef
    assertEqual (label ++ " output matches") expected output

testHmrcFixtureOutput :: TestTree
testHmrcFixtureOutput =
  testGroup
    "HMRC fixture output"
    [ testGroup
        "CG51590 Example 1 (Ms Davy)"
        [ assertFixtureFormat
            "cgtcalc format"
            "test/fixtures/hmrc-cg51590-example1.journal"
            "ACME"
            Lib.OutputGallowayCgtCalc
            [ "BUY 15/04/2020 ACME 1000 1.30000000 0.0000",
              "BUY 04/08/2020 ACME 1000 1.45000000 0.0000",
              "BUY 19/01/2021 ACME 500 1.90000000 0.0000",
              "SELL 16/03/2022 ACME 2000 3.42500000 0.0000",
              "BUY 07/04/2022 ACME 2000 3.39500000 0.0000",
              "SELL 10/12/2022 ACME 2200 3.50000000 0.0000"
            ],
          assertFixtureFormat
            "cgt-calc format"
            "test/fixtures/hmrc-cg51590-example1.journal"
            "ACME"
            Lib.OutputKapjiCgtCalc
            [ "Date,Action,Symbol,Quantity,Price,Fees,Currency",
              "2020-04-15,TRANSFER,,1,1300,0.00,GBP",
              "2020-04-15,BUY,ACME,1000,1.30000000,0.0000,GBP",
              "2020-08-04,TRANSFER,,1,1450,0.00,GBP",
              "2020-08-04,BUY,ACME,1000,1.45000000,0.0000,GBP",
              "2021-01-19,TRANSFER,,1,950,0.00,GBP",
              "2021-01-19,BUY,ACME,500,1.90000000,0.0000,GBP",
              "2022-03-16,SELL,ACME,2000,3.42500000,0.0000,GBP",
              "2022-03-16,TRANSFER,,1,-6850,0.00,GBP",
              "2022-04-07,TRANSFER,,1,6790,0.00,GBP",
              "2022-04-07,BUY,ACME,2000,3.39500000,0.0000,GBP",
              "2022-12-10,SELL,ACME,2200,3.50000000,0.0000,GBP",
              "2022-12-10,TRANSFER,,1,-7700,0.00,GBP"
            ]
        ],
      assertFixtureFormat
        "CG51590 Example 2 (Mr Browne) - cgtcalc format"
        "test/fixtures/hmrc-cg51590-example2.journal"
        "BROWNE"
        Lib.OutputGallowayCgtCalc
        [ "BUY 17/08/2020 BROWNE 10000 0.25000000 0.0000",
          "BUY 01/04/2021 BROWNE 10000 0.26000000 0.0000",
          "BUY 08/10/2021 BROWNE 4000 0.26500000 0.0000",
          "SELL 10/12/2022 BROWNE 7500 0.40000000 0.0000"
        ],
      assertFixtureFormat
        "CG51590 Example 3 (Mrs Mountain) - cgtcalc format"
        "test/fixtures/hmrc-cg51590-example3.journal"
        "MOUNTAIN"
        Lib.OutputGallowayCgtCalc
        [ "BUY 27/05/2019 MOUNTAIN 7500 2.80000000 0.0000",
          "BUY 06/02/2020 MOUNTAIN 4000 4.12500000 0.0000",
          "BUY 28/07/2020 MOUNTAIN 4000 4.25000000 0.0000",
          "BUY 31/03/2021 MOUNTAIN 6000 4.83333333 0.0000",
          "SELL 13/06/2022 MOUNTAIN 16500 6.95000000 0.0000"
        ],
      assertFixtureFormat
        "CG51590 Example 4 (The Peninsula Trust) - cgtcalc format"
        "test/fixtures/hmrc-cg51590-example4.journal"
        "PENINSULA"
        Lib.OutputGallowayCgtCalc
        [ "BUY 24/09/2019 PENINSULA 15000 0.45000000 0.0000",
          "BUY 30/01/2020 PENINSULA 9000 0.40000000 0.0000",
          "BUY 14/06/2020 PENINSULA 12000 1.15000000 0.0000",
          "BUY 26/11/2021 PENINSULA 9000 1.05000000 0.0000",
          "SELL 23/02/2022 PENINSULA 20000 1.95000000 0.0000"
        ],
      assertFixtureFormat
        "HS284 Example 2 (Mr Schneider / Mesopotamia plc) - cgtcalc format"
        "test/fixtures/hmrc-hs284-example2.journal"
        "MESO"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2020 MESO 9500 1.00000000 0.0000",
          "SELL 30/08/2021 MESO 4000 1.50000000 0.0000",
          "BUY 11/09/2021 MESO 500 1.70000000 0.0000"
        ],
      assertFixtureFormat
        "HS284 Example 3 (Ms Pierson / Lobster plc) - cgtcalc format"
        "test/fixtures/hmrc-hs284-example3.journal"
        "LOBSTER"
        Lib.OutputGallowayCgtCalc
        [ "BUY 15/04/2018 LOBSTER 1000 4.00000000 150.0000",
          "BUY 10/09/2019 LOBSTER 500 4.10000000 80.0000",
          "SELL 20/05/2021 LOBSTER 700 4.80000000 100.0000",
          "SELL 15/02/2023 LOBSTER 400 5.20000000 105.0000"
        ],
      assertFixtureFormat
        "CRYPTO22251 (Victoria) - cgtcalc format"
        "test/fixtures/hmrc-crypto22251.journal"
        "TOKENA"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2021 TOKENA 100 10.00000000 0.0000",
          "BUY 18/09/2021 TOKENA 50 2500.00000000 0.0000",
          "SELL 01/12/2021 TOKENA 50 6000.00000000 0.0000"
        ],
      assertFixtureFormat
        "CRYPTO22252 (Martyn) - cgtcalc format"
        "test/fixtures/hmrc-crypto22252.journal"
        "TOKENB"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2021 TOKENB 5000 0.10000000 0.0000",
          "SELL 23/06/2021 TOKENB 1000 0.80000000 0.0000",
          "BUY 23/06/2021 TOKENB 1600 0.62500000 0.0000",
          "SELL 23/06/2021 TOKENB 500 1.20000000 0.0000"
        ],
      assertFixtureFormat
        "CRYPTO22253 (Rachel) - cgtcalc format"
        "test/fixtures/hmrc-crypto22253.journal"
        "TOKENC"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2021 TOKENC 2000 0.50000000 0.0000",
          "SELL 31/03/2021 TOKENC 1000 0.40000000 0.0000",
          "SELL 20/04/2021 TOKENC 500 0.30000000 0.0000",
          "BUY 21/04/2021 TOKENC 700 0.25000000 0.0000",
          "BUY 28/04/2021 TOKENC 500 0.20000000 0.0000",
          "BUY 01/05/2021 TOKENC 500 0.30000000 0.0000"
        ],
      assertFixtureFormat
        "CRYPTO22254 (Daniel) - cgtcalc format"
        "test/fixtures/hmrc-crypto22254.journal"
        "TOKEND"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2021 TOKEND 8000 0.12500000 0.0000",
          "SELL 31/01/2021 TOKEND 5000 0.10000000 0.0000",
          "BUY 31/01/2021 TOKEND 4000 0.08000000 0.0000",
          "BUY 31/01/2021 TOKEND 1000 0.07500000 0.0000",
          "BUY 31/01/2021 TOKEND 1000 0.07000000 0.0000",
          "SELL 31/01/2021 TOKEND 2000 0.07100000 0.0000",
          "BUY 31/01/2021 TOKEND 500 0.07000000 0.0000"
        ],
      assertFixtureFormat
        "CRYPTO22255 (Melanie) - cgtcalc format"
        "test/fixtures/hmrc-crypto22255.journal"
        "TOKENE"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2021 TOKENE 14000 14.28571429 0.0000",
          "SELL 30/08/2021 TOKENE 4000 40.00000000 0.0000",
          "BUY 11/09/2021 TOKENE 500 35.00000000 0.0000"
        ],
      assertFixtureFormat
        "CRYPTO22256 (Gulferaz) - cgtcalc format"
        "test/fixtures/hmrc-crypto22256.journal"
        "TOKENF"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2021 TOKENF 100000 3.00000000 0.0000",
          "BUY 31/07/2021 TOKENF 10000 4.50000000 0.0000",
          "SELL 31/07/2021 TOKENF 30000 5.00000000 0.0000",
          "SELL 05/08/2021 TOKENF 20000 5.00000000 0.0000",
          "BUY 06/08/2021 TOKENF 50000 4.50000000 0.0000",
          "SELL 07/08/2021 TOKENF 100000 1.50000000 0.0000"
        ],
      testGroup
        "CRYPTO22257 (Elina)"
        [ assertFixtureFormat
            "TOKENG cgtcalc format"
            "test/fixtures/hmrc-crypto22257.journal"
            "TOKENG"
            Lib.OutputGallowayCgtCalc
            [ "BUY 01/01/2021 TOKENG 100000 3.00000000 0.0000",
              "SELL 31/08/2021 TOKENG 1000 3.20000000 0.0000",
              "BUY 31/08/2021 TOKENG 600 2.83333333 0.0000",
              "SELL 31/08/2021 TOKENG 550 3.00000000 0.0000",
              "BUY 04/09/2021 TOKENG 180 3.11111111 0.0000",
              "SELL 16/09/2021 TOKENG 400 2.70000000 0.0000",
              "BUY 27/10/2021 TOKENG 900 2.66666667 0.0000"
            ],
          assertFixtureFormat
            "TOKENH cgtcalc format"
            "test/fixtures/hmrc-crypto22257.journal"
            "TOKENH"
            Lib.OutputGallowayCgtCalc
            [ "BUY 31/08/2021 TOKENH 10000 0.32000000 0.0000",
              "SELL 31/08/2021 TOKENH 5000 0.38400000 0.0000",
              "BUY 31/08/2021 TOKENH 5000 0.35200000 0.0000",
              "SELL 04/09/2021 TOKENH 2000 0.27900000 0.0000",
              "BUY 16/09/2021 TOKENH 4000 0.27000000 0.0000",
              "SELL 27/10/2021 TOKENH 12000 0.20250000 0.0000"
            ]
        ],
      assertFixtureFormat
        "CRYPTO22280 (Terri) - cgtcalc format"
        "test/fixtures/hmrc-crypto22280.journal"
        "TOKEN"
        Lib.OutputGallowayCgtCalc
        [ "BUY 01/01/2021 TOKEN 10000 2.00000000 0.0000",
          "SELL 01/08/2021 TOKEN 1001 5.00000000 5.0000"
        ]
    ]

testExecHelpers :: TestTree
testExecHelpers =
  testGroup
    "External calculator --exec (-x) helpers & CLI parsing"
    [ testCase "formatKapjiSpinOffsCsv and formatKapjiSpinOffPricesCsv emit CSVs iff spin-off data exists" $ do
        let buyOnly = [mkTradeRow (fromGregorian 2023 1 1) Lib.Buy "GE" 10 800 0]
            spin1 =
              SpinOff
                SpinOffRow
                  { date = fromGregorian 2023 1 4,
                    commodity = "GEHC",
                    parentCommodity = "GE",
                    qty = 5,
                    balance = 5,
                    childPrice = 40,
                    parentPrice = 60,
                    expenses = 0,
                    notes = "GEHC spin-off"
                  }
            spin2 =
              SpinOff
                SpinOffRow
                  { date = fromGregorian 2024 4 2,
                    commodity = "GEV",
                    parentCommodity = "GE",
                    qty = 2.5,
                    balance = 2.5,
                    childPrice = 120,
                    parentPrice = 120,
                    expenses = 0,
                    notes = "GEV spin-off"
                  }
            unpricedSpin =
              SpinOff
                SpinOffRow
                  { date = fromGregorian 2025 1 10,
                    commodity = "SUB",
                    parentCommodity = "GE",
                    qty = 1,
                    balance = 1,
                    childPrice = 0,
                    parentPrice = 100,
                    expenses = 0,
                    notes = "Missing child price"
                  }
        assertEqual "No spin-offs -> Nothing" Nothing (formatKapjiSpinOffsCsv buyOnly)
        assertEqual "No spin-offs -> Nothing prices" Nothing (formatKapjiSpinOffPricesCsv buyOnly)
        assertEqual "Unpriced spin-off -> Nothing prices" Nothing (formatKapjiSpinOffPricesCsv [unpricedSpin])
        assertEqual
          "Deduplicated dst,src spin-offs CSV"
          (Just ["dst,src", "GEHC,GE", "GEV,GE"])
          (formatKapjiSpinOffsCsv [spin1, spin1, spin2])
        assertEqual
          "Quoted %b %d, %Y spin-off prices CSV"
          ( Just
              [ "date,symbol,price",
                "\"Jan 04, 2023\",GE,60",
                "\"Jan 04, 2023\",GEHC,40",
                "\"Apr 02, 2024\",GE,120",
                "\"Apr 02, 2024\",GEV,120"
              ]
          )
          (formatKapjiSpinOffPricesCsv [spin1, spin2, unpricedSpin]),
      testCase "buildKapjiExecArgs pipes --raw-file - and injects spin-off/ISIN files unless overridden" $ do
        let files =
              KapjiExecFiles
                { spinOffsFile = Just "spin.csv",
                  pricesFile = Just "prices.csv",
                  isinTranslationFile = Just "isin.csv"
                }
        assertEqual
          "Pipes --raw-file - and includes spin-off, prices, and ISIN files by default"
          ["--raw-file", "-", "--spin-offs-file", "spin.csv", "--prices-file", "prices.csv", "--isin-translation-file", "isin.csv", "--year", "2024"]
          (buildKapjiExecArgs files ["--year", "2024"])
        assertEqual
          "Omits flags when explicitly passed by user"
          ["--raw-file", "-", "--spin-offs-file", "custom.csv", "--prices-file=my.csv", "--isin-translation-file", "my-isin.csv"]
          (buildKapjiExecArgs files ["--spin-offs-file", "custom.csv", "--prices-file=my.csv", "--isin-translation-file", "my-isin.csv"]),
      testCase "formatKapjiCgtCalcLines and formatKapjiIsinTranslationCsv emit Market column and ISIN mappings" $ do
        let buyWlds = mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "WLDS" 10 500 0
            buyVang = mkTradeRow (fromGregorian 2023 2 10) Lib.Buy "VANGMSI" 5 1000 0
            buyAsml = mkTradeRow (fromGregorian 2023 3 10) Lib.Buy "ASML" 1 600 0
            buyGoog = mkTradeRow (fromGregorian 2023 4 10) Lib.Buy "GOOG" 2 200 0
            meta =
              Map.fromList
                [ ("WLDS", Lib.CommodityMeta {Lib.isin = mkIsin "IE00BF4RFH31", Lib.market = Just MarketLse}),
                  ("VANGMSI", Lib.CommodityMeta {Lib.isin = mkIsin "IE00B3X1LS57", Lib.market = Nothing}),
                  ("GOOG", Lib.CommodityMeta {Lib.isin = Nothing, Lib.market = Just MarketUs}),
                  ("ASML", Lib.CommodityMeta {Lib.isin = mkIsin "NL0010273215", Lib.market = Just (MarketOther "AMS")}),
                  ("UNUSED", Lib.CommodityMeta {Lib.isin = mkIsin "IE00BK5BQT80", Lib.market = Just MarketLse})
                ]
        assertEqual
          "ISIN-only (and non-LSE/US market) omits Market column while still producing ISIN CSV"
          [ "Date,Action,Symbol,Quantity,Price,Fees,Currency",
            "2023-02-10,TRANSFER,,1,1000,0.00,GBP",
            "2023-02-10,BUY,VANGMSI,5,200.00000000,0.0000,GBP",
            "2023-03-10,TRANSFER,,1,600,0.00,GBP",
            "2023-03-10,BUY,ASML,1,600.00000000,0.0000,GBP"
          ]
          (formatKapjiCgtCalcLines "£" meta [buyVang, buyAsml])
        assertEqual
          "ISIN-only commodity produces ISIN translation CSV"
          (Just ["ISIN,symbol", "IE00B3X1LS57,VANGMSI"])
          (formatKapjiIsinTranslationCsv meta [buyVang])
        assertEqual
          "Market-only commodity emits 8-column Market CSV"
          [ "Date,Action,Symbol,Quantity,Price,Fees,Currency,Market",
            "2023-04-10,TRANSFER,,1,200,0.00,GBP,",
            "2023-04-10,BUY,GOOG,2,100.00000000,0.0000,GBP,US"
          ]
          (formatKapjiCgtCalcLines "£" meta [buyGoog])
        assertEqual
          "Market-only commodity produces Nothing for ISIN translation CSV"
          Nothing
          (formatKapjiIsinTranslationCsv meta [buyGoog])
        assertEqual
          "Includes Market column when an exported commodity declares LSE or US (leaving TRANSFER & other markets blank)"
          [ "Date,Action,Symbol,Quantity,Price,Fees,Currency,Market",
            "2023-01-10,TRANSFER,,1,500,0.00,GBP,",
            "2023-01-10,BUY,WLDS,10,50.00000000,0.0000,GBP,LSE",
            "2023-02-10,TRANSFER,,1,1000,0.00,GBP,",
            "2023-02-10,BUY,VANGMSI,5,200.00000000,0.0000,GBP,"
          ]
          (formatKapjiCgtCalcLines "£" meta [buyWlds, buyVang])
        assertEqual
          "ISIN translation CSV includes only active commodities in rows"
          ( Just
              [ "ISIN,symbol",
                "IE00B3X1LS57,VANGMSI",
                "IE00BF4RFH31,WLDS"
              ]
          )
          (formatKapjiIsinTranslationCsv meta [buyWlds, buyVang])
        let dualMeta =
              Map.fromList
                [ ("VWRL", Lib.CommodityMeta {Lib.isin = mkIsin "IE00B3RBWM25", Lib.market = Just MarketLse}),
                  ("VWRD", Lib.CommodityMeta {Lib.isin = mkIsin "IE00B3RBWM25", Lib.market = Just MarketLse})
                ]
            dualRows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "VWRL" 10 900 0,
                mkTradeRow (fromGregorian 2023 2 10) Lib.Buy "VWRD" 5 450 0
              ]
        assertEqual
          "Groups multiple symbols sharing one ISIN onto a single sorted CSV row"
          (Just ["ISIN,symbol", "IE00B3RBWM25,VWRD,VWRL"])
          (formatKapjiIsinTranslationCsv dualMeta dualRows),
      testCase "CLI parser & validateExecOptions accept -o cgt-calc -x -- ... and reject invalid combinations" $ do
        case execParserPure defaultPrefs cliParserInfo ["-o", "cgt-calc", "-x", "--", "--year", "2024", "--no-report"] of
          Success opts -> do
            assertEqual "execExternal enabled" True opts.execExternal
            assertEqual "execArgs captured verbatim" ["--year", "2024", "--no-report"] opts.execArgs
            assertEqual "validateExecOptions succeeds" (Right ()) (validateExecOptions opts)
          other -> assertFailure $ "Expected CLI parse success, got: " ++ show (void other)
        assertBool
          "Rejects -x with -o text"
          (either (const True) (const False) (validateExecOptions defaultOptions {Lib.execExternal = True}))
        assertBool
          "Rejects extra positional args without -x"
          (either (const True) (const False) (validateExecOptions defaultOptions {Lib.execArgs = ["--year", "2024"]})),
      testCase "withPricesInput provides CSV lines and cleans up cleanly on early exit" $
        withSystemTempDirectory "test-prices-input" $ \tmpDir -> do
          let sampleLines = ["date,symbol,price", "\"Jan 04, 2023\",GE,60"]
          -- 1. Normal read from prices input (delay reader so FIFO writer polls ENXIO first,
          -- matching real cgt-calc startup order when +fifo is enabled)
          withPricesInput tmpDir (Just sampleLines) $
            maybe
              (assertFailure "Expected Just pricesPath")
              ( \pricesPath -> do
                  assertEqual "Uses expected backing filename for flag configuration" expectedPricesFileName (takeFileName pricesPath)
                  threadDelay 20000
                  content <- readPricesInput pricesPath
                  assertEqual "Provides exact CSV lines" (T.unlines sampleLines) content
              )
          -- 2. Early exit without ever opening the file/FIFO must not hang
          withPricesInput tmpDir (Just sampleLines) $ \mPath ->
            assertBool "Provides path and cleans up without hanging" (isJust mPath)
    ]

testExport :: TestTree
testExport =
  testGroup
    "External calculator export formats & printf precision"
    [ testSplitTransactionOutput,
      testRebaseSplitsMultiCommodity,
      testCgtCalcSplitOutput,
      testCgtCalcBuyAsTransfer,
      testCgtCalcTransferFullPrecision,
      testCgtCalcSellAsProceeds,
      testGallowayCgtCalcBuy,
      testGallowayCgtCalcSell,
      testGallowayCgtCalcSub4DpQty,
      testGallowayCgtCalcSplit,
      testDebugOutput,
      testQuantityFormatting,
      testQuantityModifiers,
      testExecHelpers,
      testHmrcFixtureOutput
    ]
