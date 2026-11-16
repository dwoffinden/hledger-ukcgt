{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.SpinOff (testSpinOffs) where

import qualified Data.Text as T
import Hledger.Read (readJournal'')
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import Test.Helpers (defaultOptions)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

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
          Right Calc.PortfolioCgtReport {Calc.pcrFinalPools, Calc.pcrTaxYears} -> do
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
        gevRes <- Lib.readJournalPortfolio "test/fixtures/spinoff-ge.journal" (defaultOptions {Lib.commodities = ["GEV"]})
        (gevComms, gevRows) <- either assertFailure pure gevRes
        assertEqual "Resolved commodity is GEV only" ["GEV"] gevComms
        case Calc.calculatePortfolioCgt gevComms gevRows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {Calc.pcrTaxYears} ->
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
        let cgtCalcLines = concatMap (Lib.rowToLine Lib.OutputKapjiCgtCalc) rows
        assertBool
          "Emits SPIN_OFF for GEHC"
          (any (T.isPrefixOf "2023-01-04,SPIN_OFF,GEHC,5.0000,,0.0000,GBP") cgtCalcLines)
        assertBool
          "Emits SPIN_OFF for GEV"
          (any (T.isPrefixOf "2024-04-02,SPIN_OFF,GEV,2.5000,,0.0000,GBP") cgtCalcLines)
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
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions journal
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {Calc.pcrFinalPools} ->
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
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions journal
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {Calc.pcrFinalPools} ->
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
          Right Calc.PortfolioCgtReport {Calc.pcrFinalPools} ->
            assertEqual
              "Consolidates GE to 10 then apportions £600 / £200"
              [ ("GE", Calc.S104Pool 10 600),
                ("GEHC", Calc.S104Pool 5 200)
              ]
              pcrFinalPools,
      testCase "Validates missing market price, empty parent pool, and partial-sale approximation warnings" $ do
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
        let (comms, rows) = Lib.extractJournalPortfolio defaultOptions jTwoHop
        case Calc.calculatePortfolioCgt comms rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right Calc.PortfolioCgtReport {Calc.pcrFinalPools} ->
            assertEqual
              "Uses 2023 2-hop USD P directives (£600 GE / £200 GEHC), not stale 2021 @ £10"
              [ ("GE", Calc.S104Pool 10 600),
                ("GEHC", Calc.S104Pool 5 200)
              ]
              pcrFinalPools
    ]
