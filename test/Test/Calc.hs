module Test.Calc (testCalc) where

import qualified Data.Text as T
import Data.Time (fromGregorian)
import Hledger.Read (readJournal'')
import Hledger.Ukcgt (CgtRow (..), TradeRow (..))
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import qualified Hledger.Ukcgt.Report.Text as ReportText
import Test.Helpers (calcFixture, defaultOptions, mkRestructuringRow, mkTradeRow)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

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
                { Calc.date = fromGregorian 2024 6 1,
                  Calc.commodity = "GOOG",
                  Calc.qty = 100,
                  Calc.grossProceeds = 10050,
                  Calc.disposalCosts = 50,
                  Calc.matches = [Calc.MatchPiece Calc.Section104 100 2000],
                  Calc.poolAfter = Calc.S104Pool 50 1000
                }
            dLoss =
              Calc.MatchedDisposal
                { Calc.date = fromGregorian 2024 9 1,
                  Calc.commodity = "GOOG",
                  Calc.qty = 50,
                  Calc.grossProceeds = 500,
                  Calc.disposalCosts = 0,
                  Calc.matches = [Calc.MatchPiece Calc.Section104 50 1500],
                  Calc.poolAfter = Calc.emptyPool
                }
            summary = Calc.buildTaxYearSummary (Calc.TaxYear 2024) [dGain, dLoss] Calc.emptyPool
        assertEqual "Disposal count" 2 summary.disposalCount
        assertEqual "Gross proceeds" 10550 summary.grossProceeds
        assertEqual "Allowable costs" 3550 summary.allowableCosts
        assertEqual "Total gains" 8000 summary.totalGains
        assertEqual "Total losses" 1000 summary.totalLosses
        assertEqual "Net gain" 7000 summary.netGain
        assertEqual "AEA for 2024/25" (Just 3000) summary.annualExemptAmount
        assertEqual "Taxable gain after £3,000 AEA" (Just 4000) summary.taxableGainSingleCommodity

        let summaryBelowAea = Calc.buildTaxYearSummary (Calc.TaxYear 2022) [dGain, dLoss] Calc.emptyPool
        assertEqual "Net gain £7,000 vs £12,300 AEA -> £0 taxable" (Just 0) summaryBelowAea.taxableGainSingleCommodity
        let summaryNetLoss = Calc.buildTaxYearSummary (Calc.TaxYear 2024) [dLoss] Calc.emptyPool
        assertEqual "Net loss -£1,000 -> £0 taxable" (Just 0) summaryNetLoss.taxableGainSingleCommodity
    ]

testCalcS104Pool :: TestTree
testCalcS104Pool =
  testGroup
    "Section 104 pooling & corporate restructurings"
    [ testCase "HMRC CG51590 Example 2 (Mr Browne - rights issue)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example2.journal" "BROWNE"
        case report.taxYears of
          [tys] -> do
            assertEqual "Tax year is 2022/23" (Calc.TaxYear 2022) tys.taxYear
            assertEqual "Allowable costs £1,925" 1925 tys.allowableCosts
            assertEqual "Net gain £1,075" 1075 tys.netGain
            assertEqual "Closing pool (16500, 4235)" (Calc.S104Pool 16500 4235) tys.closingPool
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CG51590 Example 3 (Mrs Mountain - exact repeating-decimal S104)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example3.journal" "MOUNTAIN"
        case report.taxYears of
          [tys] -> do
            assertEqual "Exact allowable cost 2755500/43" (2755500 / 43) tys.allowableCosts
            assertEqual "Penny-rounded allowable cost £64,081.40" 64081.40 (Calc.roundToPence tys.allowableCosts)
            assertEqual "Exact gain 2175525/43" (2175525 / 43) tys.netGain
            assertEqual "Penny-rounded gain £50,593.60" 50593.60 (Calc.roundToPence tys.netGain)
            assertEqual "Remaining pool qty 5000" 5000 report.finalPool.qty
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CG51590 Example 4 (The Peninsula Trust - two rights issues)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example4.journal" "PENINSULA"
        case report.taxYears of
          [tys] -> do
            assertEqual "Exact allowable cost 44800/3" (44800 / 3) tys.allowableCosts
            assertEqual "Penny-rounded allowable cost £14,933.33" 14933.33 (Calc.roundToPence tys.allowableCosts)
            assertEqual "Exact gain 72200/3" (72200 / 3) tys.netGain
            assertEqual "Penny-rounded gain £24,066.67" 24066.67 (Calc.roundToPence tys.netGain)
            assertEqual "Closing pool (25000, 56000/3)" (Calc.S104Pool 25000 (56000 / 3)) report.finalPool
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC HS284 Example 3 (Ms Pierson / Lobster plc - dealing fees across two tax years)" $ do
        report <- calcFixture "test/fixtures/hmrc-hs284-example3.journal" "LOBSTER"
        case report.taxYears of
          [tys1, tys2] -> do
            assertEqual "Year 1 is 2021/22" (Calc.TaxYear 2021) tys1.taxYear
            assertEqual "Year 1 allowable cost £3,030.67" 3030.67 (Calc.roundToPence tys1.allowableCosts)
            assertEqual "Year 1 gain £329.33" 329.33 (Calc.roundToPence tys1.netGain)
            assertEqual "Year 1 closing pool (800, 10048/3)" (Calc.S104Pool 800 (10048 / 3)) tys1.closingPool

            assertEqual "Year 2 is 2022/23" (Calc.TaxYear 2022) tys2.taxYear
            assertEqual "Year 2 allowable cost £1,779.67" 1779.67 (Calc.roundToPence tys2.allowableCosts)
            assertEqual "Year 2 gain £300.33" 300.33 (Calc.roundToPence tys2.netGain)
            assertEqual "Year 2 closing pool (400, 5024/3)" (Calc.S104Pool 400 (5024 / 3)) tys2.closingPool
          other -> assertFailure $ "Expected 2 tax year summaries, got " ++ show (length other),
      testCase "HMRC CRYPTO22251 (Victoria - basic S104 disposal exceeding AEA)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22251.journal" "TOKENA"
        case report.taxYears of
          [tys] -> do
            assertEqual "Allowable costs £42,000" 42000 tys.allowableCosts
            assertEqual "Net gain £258,000" 258000 tys.netGain
            assertEqual "Taxable gain after £12,300 AEA is £245,700" (Just 245700) tys.taxableGainSingleCommodity
            assertEqual "Final pool (100, 84000)" (Calc.S104Pool 100 84000) report.finalPool
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CRYPTO22280 (Terri - fees satisfied in tokens)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22280.journal" "TOKEN"
        case report.taxYears of
          [tys] -> do
            assertEqual "Gross proceeds £5,005" 5005 tys.grossProceeds
            assertEqual "Allowable costs £2,007" 2007 tys.allowableCosts
            assertEqual "Net gain £2,998" 2998 tys.netGain
            assertEqual "Final pool (8999, 17998)" (Calc.S104Pool 8999 17998) report.finalPool
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "2-for-1 stock split scales S104 pool quantity while preserving pool cost" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "GSK" 100 1000 0,
                mkRestructuringRow (fromGregorian 2023 3 1) "GSK" 100 200,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "GSK" 50 400 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool is (150, 750)" (Calc.S104Pool 150 750) report.finalPool
            case report.taxYears of
              [tys] -> do
                assertEqual "Allowable cost £250" 250 tys.allowableCosts
                assertEqual "Gain £150" 150 tys.netGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "1-for-10 consolidation reduces S104 pool quantity while preserving pool cost" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "TSCO" 100 1000 0,
                mkRestructuringRow (fromGregorian 2023 3 1) "TSCO" 100 10,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "TSCO" 4 500 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool is (6, 600)" (Calc.S104Pool 6 600) report.finalPool
            case report.taxYears of
              [tys] -> do
                assertEqual "Allowable cost £400" 400 tys.allowableCosts
                assertEqual "Gain £100" 100 tys.netGain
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
            assertEqual "Final pool is (25, 1000)" (Calc.S104Pool 25 1000) report.finalPool
            case report.taxYears of
              [tys1, tys2] -> do
                assertEqual "Year 1 closing pool is empty" Calc.emptyPool tys1.closingPool
                assertEqual "Year 1 gain £500" 500 tys1.netGain
                assertEqual "Year 2 gain £200" 200 tys2.netGain
              other -> assertFailure $ "Expected 2 tax years, got " ++ show (length other),
      testCase "Selling more shares than held returns InsufficientShares error" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 5 1) Lib.Buy "GOOG" 50 500 0,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "GOOG" 60 720 0
              ]
        assertEqual
          "Returns InsufficientShares"
          (Left (Calc.InsufficientShares (fromGregorian 2023 6 1) "GOOG" 60 50))
          (Calc.calculateCgt rows),
      testCase "Restructuring on an empty S104 pool returns InvalidRestructuring error" $ do
        let rows = [mkRestructuringRow (fromGregorian 2023 3 1) "GOOG" 100 200]
        assertEqual
          "Returns InvalidRestructuring"
          (Left (Calc.InvalidRestructuring (fromGregorian 2023 3 1) "GOOG" 100 200 0))
          (Calc.calculateCgt rows)
    ]

testCalcSameDay :: TestTree
testCalcSameDay =
  testGroup
    "Same-day aggregation & matching (s.105)"
    [ testCase "HMRC CRYPTO22252 (Martyn - same-day match with excess buy entering S104 pool)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22252.journal" "TOKENB"
        assertEqual "Final S104 pool is (5100, 562.50)" (Calc.S104Pool 5100 (1125 / 2)) report.finalPool
        case report.taxYears of
          [tys] -> do
            assertEqual "Tax year is 2021/22" (Calc.TaxYear 2021) tys.taxYear
            assertEqual "Two same-day sells count as 1 disposal" 1 tys.disposalCount
            assertEqual "Gross proceeds £1,400" 1400 tys.grossProceeds
            assertEqual "Allowable costs £937.50" (1875 / 2) tys.allowableCosts
            assertEqual "Net gain £462.50" (925 / 2) tys.netGain
            assertEqual "Closing pool is (5100, 562.50)" (Calc.S104Pool 5100 (1125 / 2)) tys.closingPool
            case tys.disposals of
              [md] -> do
                assertEqual
                  "Matched wholly under SameDay"
                  [Calc.MatchPiece Calc.SameDay 1500 (1875 / 2)]
                  md.matches
                assertEqual
                  "Post-disposal pool includes excess 100 tokens (£62.50)"
                  (Calc.S104Pool 5100 (1125 / 2))
                  md.poolAfter
              other -> assertFailure $ "Expected 1 disposal, got " ++ show (length other)
          other -> assertFailure $ "Expected 1 tax year summary, got " ++ show (length other),
      testCase "HMRC CRYPTO22254 (Daniel - same-day match overflowing into S104 pool)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22254.journal" "TOKEND"
        assertEqual "Final S104 pool is (7500, 937.50)" (Calc.S104Pool 7500 (1875 / 2)) report.finalPool
        case report.taxYears of
          [tys] -> do
            assertEqual "Tax year is 2020/21" (Calc.TaxYear 2020) tys.taxYear
            assertEqual "Same-day sells count as 1 disposal" 1 tys.disposalCount
            assertEqual "Gross proceeds £642" 642 tys.grossProceeds
            assertEqual "Allowable costs £562.50" (1125 / 2) tys.allowableCosts
            assertEqual "Total gains £79.50" (159 / 2) tys.totalGains
            assertEqual "Total losses £0" 0 tys.totalLosses
            assertEqual "Net gain £79.50" (159 / 2) tys.netGain
            case tys.disposals of
              [md] ->
                assertEqual
                  "Matched 6,500 SameDay (£500) + 500 Section104 (£62.50)"
                  [ Calc.MatchPiece Calc.SameDay 6500 500,
                    Calc.MatchPiece Calc.Section104 500 (125 / 2)
                  ]
                  md.matches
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
            assertEqual "Final pool remains empty" Calc.emptyPool report.finalPool
            case report.taxYears of
              [tys] -> do
                assertEqual "Allowable costs £1,015 (£1,005 buy + £10 sell fee)" 1015 tys.allowableCosts
                assertEqual "Net gain £185" 185 tys.netGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Same-day partial match apportions buy fees and stamp duty pro-rata" $ do
        let d = fromGregorian 2024 6 10
            buy1 =
              Trade
                TradeRow
                  { date = d,
                    tradeType = Lib.Buy,
                    commodity = "BARC",
                    qty = 100,
                    price = 10,
                    grossAmount = 1000,
                    expenses = 10,
                    tax = 5,
                    balance = 0,
                    notes = ""
                  }
            buy2 =
              Trade
                TradeRow
                  { date = d,
                    tradeType = Lib.Buy,
                    commodity = "BARC",
                    qty = 100,
                    price = 12,
                    grossAmount = 1200,
                    expenses = 10,
                    tax = 6,
                    balance = 0,
                    notes = ""
                  }
            sell = mkTradeRow d Lib.Sell "BARC" 150 1800 15
        case Calc.calculateCgt [buy1, sell, buy2] of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Remaining 50 shares carry 1/4 of cost + fees + tax" (Calc.S104Pool 50 (2231 / 4)) report.finalPool
            case report.taxYears of
              [tys] -> do
                assertEqual "Allowable cost is 6693/4 + 15 = 6753/4" (6753 / 4) tys.allowableCosts
                assertEqual "Gain is 1800 - 6753/4 = 447/4" (447 / 4) tys.netGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Intra-day stock split acts as a boundary between pre-split and post-split trades" $ do
        let d = fromGregorian 2024 6 10
            rows =
              [ mkTradeRow d Lib.Buy "GSK" 100 1000 0,
                mkRestructuringRow d "GSK" 100 200,
                mkTradeRow d Lib.Sell "GSK" 50 400 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final pool is (150, 750)" (Calc.S104Pool 150 750) report.finalPool
            case report.taxYears of
              [tys] -> do
                assertEqual "Allowable cost £250" 250 tys.allowableCosts
                assertEqual "Gain £150" 150 tys.netGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other)
    ]

testCalcBedAndBreakfast :: TestTree
testCalcBedAndBreakfast =
  testGroup
    "30-day Bed & Breakfast matching (s.106A(5) & s.106A(6))"
    [ testCase "HMRC CG51590 Example 1 (Ms Davy - cross-tax-year B&B + S104 disposal)" $ do
        report <- calcFixture "test/fixtures/hmrc-cg51590-example1.journal" "ACME"
        assertEqual "Final pool is (300, 444)" (Calc.S104Pool 300 444) report.finalPool
        case report.taxYears of
          [tys1, tys2] -> do
            assertEqual "Year 1 is 2021/22" (Calc.TaxYear 2021) tys1.taxYear
            assertEqual "Year 1 allowable costs £6,790" 6790 tys1.allowableCosts
            assertEqual "Year 1 gain £60" 60 tys1.netGain
            assertEqual "Year 1 closing pool untouched at (2500, 3700)" (Calc.S104Pool 2500 3700) tys1.closingPool
            case tys1.disposals of
              [md1] ->
                assertEqual
                  "Year 1 disposal matched B&B against 2022-04-07"
                  [Calc.MatchPiece (Calc.BedAndBreakfast (fromGregorian 2022 4 7)) 2000 6790]
                  md1.matches
              other -> assertFailure $ "Expected 1 disposal in 2021/22, got " ++ show (length other)

            assertEqual "Year 2 is 2022/23" (Calc.TaxYear 2022) tys2.taxYear
            assertEqual "Year 2 allowable costs £3,256" 3256 tys2.allowableCosts
            assertEqual "Year 2 gain £4,444" 4444 tys2.netGain
            assertEqual "Year 2 closing pool (300, 444)" (Calc.S104Pool 300 444) tys2.closingPool
          other -> assertFailure $ "Expected 2 tax years, got " ++ show (length other),
      testCase "HMRC HS284 Example 2 (Mr Schneider - partial B&B loss + partial S104 gain)" $ do
        report <- calcFixture "test/fixtures/hmrc-hs284-example2.journal" "MESO"
        assertEqual "Final pool is (6000, 6000)" (Calc.S104Pool 6000 6000) report.finalPool
        case report.taxYears of
          [tys] -> do
            assertEqual "Tax year is 2021/22" (Calc.TaxYear 2021) tys.taxYear
            assertEqual "Allowable costs £4,350" 4350 tys.allowableCosts
            assertEqual "Net gain £1,650" 1650 tys.netGain
            case tys.disposals of
              [md] ->
                assertEqual
                  "Matched 500 B&B (£850) + 3,500 S104 (£3,500)"
                  [ Calc.MatchPiece (Calc.BedAndBreakfast (fromGregorian 2021 9 11)) 500 850,
                    Calc.MatchPiece Calc.Section104 3500 3500
                  ]
                  md.matches
              other -> assertFailure $ "Expected 1 disposal, got " ++ show (length other)
          other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "HMRC CRYPTO22253 (Rachel - FIFO B&B across two disposals and three buys)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22253.journal" "TOKENC"
        assertEqual "Final pool is (2200, 1060)" (Calc.S104Pool 2200 1060) report.finalPool
        case report.taxYears of
          [tys1, tys2] -> do
            assertEqual "Year 1 is 2020/21" (Calc.TaxYear 2020) tys1.taxYear
            assertEqual "Year 1 allowable costs £235" 235 tys1.allowableCosts
            assertEqual "Year 1 gain £165" 165 tys1.netGain
            assertEqual "Year 1 closing pool (2000, 1000)" (Calc.S104Pool 2000 1000) tys1.closingPool

            assertEqual "Year 2 is 2021/22" (Calc.TaxYear 2021) tys2.taxYear
            assertEqual "Year 2 allowable costs £130" 130 tys2.allowableCosts
            assertEqual "Year 2 gain £20" 20 tys2.netGain
            assertEqual "Year 2 closing pool (2200, 1060)" (Calc.S104Pool 2200 1060) tys2.closingPool
          other -> assertFailure $ "Expected 2 tax years, got " ++ show (length other),
      testCase "HMRC CRYPTO22255 (Melanie - partial B&B + repeating-decimal S104 pool)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22255.journal" "TOKENE"
        assertEqual "Final pool is (10500, 150000)" (Calc.S104Pool 10500 150000) report.finalPool
        case report.taxYears of
          [tys] -> do
            assertEqual "Exact allowable costs £67,500" 67500 tys.allowableCosts
            assertEqual "Exact gain £92,500" 92500 tys.netGain
          other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "HMRC CRYPTO22256 (Gulferaz - combined SameDay, B&B, and S104)" $ do
        report <- calcFixture "test/fixtures/hmrc-crypto22256.journal" "TOKENF"
        assertEqual "Final pool is (10000, 345000/11)" (Calc.S104Pool 10000 (345000 / 11)) report.finalPool
        case report.taxYears of
          [tys] -> do
            assertEqual "3 disposals in 2021/22" 3 tys.disposalCount
            assertEqual "Total gains £25,000" 25000 tys.totalGains
            assertEqual "Exact losses 1800000/11" (1800000 / 11) tys.totalLosses
            assertEqual "Penny-rounded losses £163,636.36" 163636.36 (Calc.roundToPence tys.totalLosses)
            assertEqual "Penny-rounded allowable costs £538,636.36" 538636.36 (Calc.roundToPence tys.allowableCosts)
          other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "HMRC CRYPTO22257 (Elina - crypto-to-crypto exchanges across TOKENG and TOKENH)" $ do
        reportG <- calcFixture "test/fixtures/hmrc-crypto22257.journal" "TOKENG"
        case reportG.taxYears of
          [tysG] -> do
            assertEqual "TOKENG total gains £280" 280 tysG.totalGains
            assertEqual "TOKENG total losses £120" 120 tysG.totalLosses
            assertEqual "TOKENG net gain £160" 160 tysG.netGain
            assertEqual "TOKENG allowable costs £5,770" 5770 tysG.allowableCosts
          other -> assertFailure $ "Expected 1 TOKENG tax year, got " ++ show (length other)

        reportH <- calcFixture "test/fixtures/hmrc-crypto22257.journal" "TOKENH"
        assertEqual "TOKENH final pool is empty" Calc.emptyPool reportH.finalPool
        case reportH.taxYears of
          [tysH] -> do
            assertEqual "TOKENH penny-rounded gains £284.67" 284.67 (Calc.roundToPence tysH.totalGains)
            assertEqual "TOKENH penny-rounded losses £1,416.67" 1416.67 (Calc.roundToPence tysH.totalLosses)
            assertEqual "TOKENH allowable costs £6,040" 6040 tysH.allowableCosts
          other -> assertFailure $ "Expected 1 TOKENH tax year, got " ++ show (length other),
      testCase "30-day boundary: day +30 matches via B&B whereas day +31 falls through to S104" $ do
        let rows30 =
              [ mkTradeRow (fromGregorian 2024 1 1) Lib.Buy "GOOG" 100 1000 0,
                mkTradeRow (fromGregorian 2024 6 1) Lib.Sell "GOOG" 50 750 0,
                mkTradeRow (fromGregorian 2024 7 1) Lib.Buy "GOOG" 50 600 0
              ]
            rows31 =
              [ mkTradeRow (fromGregorian 2024 1 1) Lib.Buy "GOOG" 100 1000 0,
                mkTradeRow (fromGregorian 2024 6 1) Lib.Sell "GOOG" 50 750 0,
                mkTradeRow (fromGregorian 2024 7 2) Lib.Buy "GOOG" 50 600 0
              ]
        case ((.taxYears) <$> Calc.calculateCgt rows30, (.taxYears) <$> Calc.calculateCgt rows31) of
          (Right [tys30], Right [tys31]) -> do
            assertEqual "Day +30 uses £600 B&B cost -> £150 gain" 150 tys30.netGain
            assertEqual "Day +31 uses £500 S104 cost -> £250 gain" 250 tys31.netGain
          other -> assertFailure $ "Unexpected calculation result: " ++ show other,
      testCase "2-for-1 stock split inside 30-day B&B window normalizes quantities and costs (s.106A(6))" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "GSK" 150 1500 0,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "GSK" 100 1500 0,
                mkRestructuringRow (fromGregorian 2023 6 10) "GSK" 50 100,
                mkTradeRow (fromGregorian 2023 6 20) Lib.Buy "GSK" 120 600 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final post-split pool is (220, 1100)" (Calc.S104Pool 220 1100) report.finalPool
            case report.taxYears of
              [tys] -> do
                assertEqual "Allowable costs £1,000" 1000 tys.allowableCosts
                assertEqual "Net gain £500" 500 tys.netGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "1-for-10 share consolidation inside 30-day B&B window normalizes quantities and costs (s.106A(6))" $ do
        let rows =
              [ mkTradeRow (fromGregorian 2023 1 10) Lib.Buy "TSCO" 200 2000 0,
                mkTradeRow (fromGregorian 2023 6 1) Lib.Sell "TSCO" 100 1500 0,
                mkRestructuringRow (fromGregorian 2023 6 10) "TSCO" 100 10,
                mkTradeRow (fromGregorian 2023 6 20) Lib.Buy "TSCO" 6 900 0
              ]
        case Calc.calculateCgt rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Final post-consolidation pool is (16, 1600)" (Calc.S104Pool 16 1600) report.finalPool
            case report.taxYears of
              [tys] -> do
                assertEqual "Allowable costs £1,300" 1300 tys.allowableCosts
                assertEqual "Net gain £200" 200 tys.netGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Morgan Stanley (MSSB) synthetic example matches cgt-calc across all 4 tax years" $ do
        report <- calcFixture "examples/mssb/mssb.journal" "GOOG"
        assertEqual "Final pool qty is 14 GOOG" 14 report.finalPool.qty
        assertEqual "Final pool cost rounds to £1,454.07" 1454.07 (Calc.roundToPence report.finalPool.cost)
        case report.taxYears of
          [tys21, tys22, tys24, tys25] -> do
            assertEqual "2021/22 net gain £89.97" 89.97 (Calc.roundToPence tys21.netGain)
            assertEqual "2022/23 net loss -£19.64" (-19.64) (Calc.roundToPence tys22.netGain)
            assertEqual "2022/23 closing pool cost £896.69" 896.69 (Calc.roundToPence tys22.closingPool.cost)
            assertEqual "2024/25 net gain £42.53" 42.53 (Calc.roundToPence tys24.netGain)
            assertEqual "2024/25 closing S104 pool qty is 12 GOOG" 12 tys24.closingPool.qty
            assertEqual "2024/25 closing S104 pool cost £1,191.97" 1191.97 (Calc.roundToPence tys24.closingPool.cost)
            assertEqual "2025/26 net loss -£22.41" (-22.41) (Calc.roundToPence tys25.netGain)
            assertEqual "2025/26 allowable costs £585.34" 585.34 (Calc.roundToPence tys25.allowableCosts)
          other -> assertFailure $ "Expected 4 tax years, got " ++ show (length other)
    ]

testPortfolioAggregation :: TestTree
testPortfolioAggregation =
  testGroup
    "Portfolio multi-commodity CGT aggregation"
    [ testCase "HMRC CRYPTO22257 auto-discovers TOKENG + TOKENH and aggregates cross-commodity CGT" $ do
        portRes <- Lib.readJournalPortfolio "test/fixtures/hmrc-crypto22257.journal" defaultOptions
        (comms, rows) <- either assertFailure pure portRes
        assertEqual "Discovers TOKENG and TOKENH" ["TOKENG", "TOKENH"] comms
        assertEqual "Extracts all 13 trade rows across both tokens" 13 (length rows)
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual
              "Final pools for TOKENG and TOKENH"
              [("TOKENG", Calc.S104Pool 99730 298890), ("TOKENH", Calc.emptyPool)]
              report.finalPools
            case report.taxYears of
              [ptys] -> do
                assertEqual "5 combined disposals in 2021/22" 5 ptys.disposalCount
                assertEqual "Combined gross proceeds £10,838" 10838 ptys.grossProceeds
                assertEqual "Combined allowable costs £11,810" 11810 ptys.allowableCosts
                assertEqual "Combined gains 1694/3 (£564.67)" (1694 / 3) ptys.totalGains
                assertEqual "Combined losses 4610/3 (£1,536.67)" (4610 / 3) ptys.totalLosses
                assertEqual "Combined net loss -£972" (-972) ptys.netGain
                assertEqual "Taxable gain £0" (Just 0) ptys.taxableGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other)
        case ReportText.renderPortfolioTextReport comms "£" rows of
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
          Right report ->
            case report.taxYears of
              [ptys] -> do
                assertEqual "Pre-Budget gains £2,500" 2500 (Calc.portfolioGainsBeforeAutumnBudget2024 ptys)
                assertEqual "Post-Budget gains £2,000" 2000 (Calc.portfolioGainsFromAutumnBudget2024 ptys)
                assertEqual "Total gains £4,500" 4500 ptys.totalGains
                assertEqual "Total losses £500" 500 ptys.totalLosses
                assertEqual "Net gain £4,000" 4000 ptys.netGain
                assertEqual "Taxable gain after single £3,000 AEA is £1,000" (Just 1000) ptys.taxableGain
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Freetrade synthetic example auto-discovers 3IN, AAPL, BT.A, SWDA and computes 2024/25 CGT" $ do
        portRes <- Lib.readJournalPortfolio "examples/freetrade/freetrade.journal" defaultOptions
        (comms, rows) <- either assertFailure pure portRes
        assertEqual "Auto-discovers 3IN, AAPL, BT.A, SWDA" ["3IN", "AAPL", "BT.A", "SWDA"] comms
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report ->
            case report.taxYears of
              [ptys] -> do
                assertEqual "4 disposals in 2024/25" 4 ptys.disposalCount
                assertEqual "Disposal proceeds £2,340" 2340 ptys.grossProceeds
                assertEqual "Pre-ERI allowable costs £1,896.91" 1896.91 (Calc.roundToPence ptys.allowableCosts)
                assertEqual "Pre-ERI net gain £443.09" 443.09 (Calc.roundToPence ptys.netGain)
                assertEqual "Pre-Budget gain £186.20" 186.20 (Calc.roundToPence (Calc.portfolioGainsBeforeAutumnBudget2024 ptys))
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Trading 212 synthetic example auto-discovers LLOY, NVDA, SAP, VUAG and computes 2024/25 CGT" $ do
        portRes <- Lib.readJournalPortfolio "examples/trading212/trading212.journal" defaultOptions
        (comms, rows) <- either assertFailure pure portRes
        assertEqual "Auto-discovers LLOY, NVDA, SAP, VUAG" ["LLOY", "NVDA", "SAP", "VUAG"] comms
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report ->
            case report.taxYears of
              [ptys] -> do
                assertEqual "4 disposals in 2024/25" 4 ptys.disposalCount
                assertEqual "Disposal proceeds £2,680" 2680 ptys.grossProceeds
                assertEqual "Pre-ERI allowable costs £2,167.33" 2167.33 (Calc.roundToPence ptys.allowableCosts)
                assertEqual "Pre-ERI net gain £512.67" 512.67 (Calc.roundToPence ptys.netGain)
                assertEqual "Pre-Budget gain £98.35" 98.35 (Calc.roundToPence (Calc.portfolioGainsBeforeAutumnBudget2024 ptys))
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other),
      testCase "Vanguard UK synthetic example excludes ISA & SIPP and computes GIA CGT" $ do
        portRes <- Lib.readJournalPortfolio "examples/vanguard/vanguard.journal" defaultOptions
        (comms, rows) <- either assertFailure pure portRes
        assertEqual "Auto-discovers GIA-only VGLS80A and VUSA (excluding ISA VAFTGAG and SIPP VWRP)" ["VGLS80A", "VUSA"] comms
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report ->
            case report.taxYears of
              [ptys] -> do
                assertEqual "2 disposals in 2024/25" 2 ptys.disposalCount
                assertEqual "Disposal proceeds £10,300" 10300 ptys.grossProceeds
                assertEqual "Pre-ERI allowable costs £8,944.52" 8944.52 (Calc.roundToPence ptys.allowableCosts)
                assertEqual "Pre-ERI net gain £1,355.48" 1355.48 (Calc.roundToPence ptys.netGain)
                assertEqual "Pre-Budget gain £760.48" 760.48 (Calc.roundToPence (Calc.portfolioGainsBeforeAutumnBudget2024 ptys))
              other -> assertFailure $ "Expected 1 tax year, got " ++ show (length other)
    ]

testCalc :: TestTree
testCalc =
  testGroup
    "UK CGT calculation engine"
    [ testCalcCoreTypes,
      testCalcS104Pool,
      testCalcSameDay,
      testCalcBedAndBreakfast,
      testPortfolioAggregation
    ]
