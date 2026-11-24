module Test.Eri (testEri) where

import Control.Monad (void)
import Data.Either (isLeft)
import Data.Maybe (maybeToList)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (fromGregorian)
import Hledger.Read (readJournal'')
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import Hledger.Ukcgt.Cli (cliParserInfo)
import qualified Hledger.Ukcgt.Report.Text as ReportText
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Helpers (defaultOptions)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

testEriParsing :: TestTree
testEriParsing =
  testGroup
    "ERI CSV parsing & directory loading"
    [ testCase "eriDistributionDate adds 6 calendar months with month-end clamping" $ do
        assertEqual "2023-06-30 + 6m -> 2023-12-30" (fromGregorian 2023 12 30) (Lib.eriDistributionDate (fromGregorian 2023 6 30))
        assertEqual "2023-12-31 + 6m -> 2024-06-30" (fromGregorian 2024 6 30) (Lib.eriDistributionDate (fromGregorian 2023 12 31))
        assertEqual "2023-08-31 + 6m -> 2024-02-29 (leap year)" (fromGregorian 2024 2 29) (Lib.eriDistributionDate (fromGregorian 2023 8 31)),
      testCase "parseEriCsv handles cgt-calc DD/MM/YYYY, ISO dates, BOM, CRLF, quotes, and reordered headers" $ do
        let csvText =
              T.intercalate
                "\r\n"
                [ "\xFEFF\&Currency,ISIN,Excess of reporting income over distribution,Fund Reporting Period End Date",
                  "GBP,ie00b3x1ls57,0.05217,31/12/2023",
                  "",
                  "\"usd\",\"IE00BF4RFH31\",\"0.11290\",\"2023-06-30\""
                ]
        case Lib.parseEriCsv "test.csv" csvText of
          Left err -> assertFailure err
          Right recs ->
            assertEqual
              "Parses normalized EriRecords"
              [ Lib.EriRecord
                  { Lib.isin = "IE00B3X1LS57",
                    Lib.reportingPeriodEnd = fromGregorian 2023 12 31,
                    Lib.currency = "GBP",
                    Lib.eriPerUnit = 5217 / 100000
                  },
                Lib.EriRecord
                  { Lib.isin = "IE00BF4RFH31",
                    Lib.reportingPeriodEnd = fromGregorian 2023 6 30,
                    Lib.currency = "USD",
                    Lib.eriPerUnit = 1129 / 10000
                  }
              ]
              recs,
      testCase "parseEriCsv rejects missing columns, invalid dates, and negative amounts" $ do
        assertBool "Empty CSV fails" (isLeft (Lib.parseEriCsv "empty.csv" ""))
        assertBool "Missing column fails" (isLeft (Lib.parseEriCsv "bad.csv" "ISIN,Currency\nIE00BF4RFH31,USD\n"))
        assertBool
          "Bad date fails"
          ( isLeft $
              Lib.parseEriCsv
                "bad-date.csv"
                "ISIN,Fund Reporting Period End Date,Currency,Excess of reporting income over distribution\nIE00BF4RFH31,31-12-2023,USD,0.1\n"
          )
        assertBool
          "Negative ERI fails"
          ( isLeft $
              Lib.parseEriCsv
                "neg.csv"
                "ISIN,Fund Reporting Period End Date,Currency,Excess of reporting income over distribution\nIE00BF4RFH31,30/06/2023,USD,-0.01\n"
          ),
      testCase "loadEriFiles loads directories of CSVs and applies later overrides" $
        withSystemTempDirectory "test-eri-dir" $ \tmpDir -> do
          let csvA = tmpDir </> "a.csv"
              csvB = tmpDir </> "b.csv"
              overrideFile = tmpDir </> "override.txt"
          TIO.writeFile
            csvA
            ( T.unlines
                [ "ISIN,Fund Reporting Period End Date,Currency,Excess of reporting income over distribution",
                  "IE00B3X1LS57,31/12/2023,GBP,0.05217"
                ]
            )
          TIO.writeFile
            csvB
            ( T.unlines
                [ "ISIN,Fund Reporting Period End Date,Currency,Excess of reporting income over distribution",
                  "IE00BF4RFH31,30/06/2023,USD,0.11290"
                ]
            )
          -- Ignored in directory scan because extension is not .csv, used as explicit override file
          TIO.writeFile
            overrideFile
            ( T.unlines
                [ "ISIN,Fund Reporting Period End Date,Currency,Excess of reporting income over distribution",
                  "IE00B3X1LS57,31/12/2023,GBP,0.09999"
                ]
            )
          resDir <- Lib.loadEriFiles [tmpDir]
          recsDir <- either assertFailure pure resDir
          assertEqual "Directory load finds both CSVs" 2 (length recsDir)

          resOverride <- Lib.loadEriFiles [tmpDir, overrideFile]
          recsOverride <- either assertFailure pure resOverride
          assertEqual
            "Explicit second file overrides earlier (ISIN, date) record"
            [ Lib.EriRecord "IE00B3X1LS57" (fromGregorian 2023 12 31) "GBP" (9999 / 100000),
              Lib.EriRecord "IE00BF4RFH31" (fromGregorian 2023 6 30) "USD" (1129 / 10000)
            ]
            recsOverride

          resMissing <- Lib.loadEriFiles [tmpDir </> "nope.csv"]
          assertBool "Missing path returns Left" (isLeft resMissing)
    ]

testEriCalculation :: TestTree
testEriCalculation =
  testGroup
    "Native ERI S104 uplift & tax-year attribution"
    [ testCase "Applies GBP and FX-converted USD ERI uplifts, skips zero/unheld rows, and matches cgt-calc" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "commodity £1,000.00",
                "commodity 1,000.00 VANGMSI  ; ISIN: IE00B3X1LS57",
                "commodity 1,000. WLDS  ; isin: IE00BF4RFH31, market: LSE",
                "",
                "P 2023-12-30 $ £0.798084597",
                "",
                "2023-06-01 Buy reporting funds",
                "  assets:broker    100 VANGMSI @ £200",
                "  assets:broker    100 WLDS @ £5",
                "  assets:cash     -£20,500",
                "",
                "2024-02-01 Sell WLDS after 2023-12-30 distribution date",
                "  assets:broker   -100 WLDS @ £6",
                "  assets:cash      £600",
                "",
                "2024-08-01 Sell VANGMSI after 2024-06-30 distribution date",
                "  assets:broker   -100 VANGMSI @ £220",
                "  assets:cash      £22,000"
              ]
        let eriRecords =
              [ -- Unheld 2021 USD row with no 2021 FX P directive must NOT fail
                Lib.EriRecord "IE00BF4RFH31" (fromGregorian 2021 6 30) "USD" (1 / 10),
                -- Held 2023 USD row ($0.11290 * 100 * 0.798084597 = £9.010375...)
                Lib.EriRecord "IE00BF4RFH31" (fromGregorian 2023 6 30) "USD" (1129 / 10000),
                -- Zero-ERI row must be ignored cleanly
                Lib.EriRecord "IE00B3X1LS57" (fromGregorian 2023 6 30) "GBP" 0,
                -- Held 2023 GBP row (£0.05217 * 100 = £5.217)
                Lib.EriRecord "IE00B3X1LS57" (fromGregorian 2023 12 31) "GBP" (5217 / 100000)
              ]
            ep = Lib.extractJournalPortfolioWithEri defaultOptions eriRecords journal
        case Calc.calculatePortfolioCgtWithEri ep.resolvedCommodities ep.resolvedEris ep.rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual "Records 2 non-zero held ERI events" 2 (length report.eriEvents)
            case report.taxYears of
              [ty23, ty24] -> do
                assertEqual "2023/24 WLDS allowable costs £509.01" 509.01 (Calc.roundToPence ty23.allowableCosts)
                assertEqual "2023/24 WLDS net gain £90.99" 90.99 (Calc.roundToPence ty23.netGain)
                assertEqual "2024/25 VANGMSI exact allowable costs" (20000 + 5217 / 1000) ty24.allowableCosts
                assertEqual "2024/25 VANGMSI penny-rounded allowable costs £20,005.22" 20005.22 (Calc.roundToPence ty24.allowableCosts)
                assertEqual "2024/25 VANGMSI penny-rounded gain £1,994.78" 1994.78 (Calc.roundToPence ty24.netGain)
              other -> assertFailure $ "Expected 2 tax years, got " ++ show (length other)
        case ReportText.renderPortfolioTextReportWithDetails ep.resolvedCommodities "£" ep.valuations ep.resolvedEris ep.rows of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Shows 2023/24 ERI section" (T.isInfixOf "Excess Reported Income (taxable as income in 2023/24):" txt)
            assertBool "Shows 2023/24 WLDS ERI total £9.01" (T.isInfixOf "Total ERI for 2023/24: £9.01" txt)
            assertBool "Shows 2024/25 ERI section" (T.isInfixOf "Excess Reported Income (taxable as income in 2024/25):" txt)
            assertBool "Shows 2024/25 VANGMSI ERI total £5.22" (T.isInfixOf "Total ERI for 2024/25: £5.22" txt),
      testCase "Missing FX P directive for held foreign-currency ERI returns MissingEriFxRate error" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "commodity 1,000. WLDS  ; isin: IE00BF4RFH31",
                "2023-06-01 Buy WLDS",
                "  assets:broker    10 WLDS @ £5",
                "  assets:cash     -£50"
              ]
        let eris = [Lib.EriRecord "IE00BF4RFH31" (fromGregorian 2023 6 30) "USD" (1 / 10)]
            ep = Lib.extractJournalPortfolioWithEri defaultOptions eris journal
        case Calc.calculatePortfolioCgtWithEri ep.resolvedCommodities ep.resolvedEris ep.rows of
          Left (Calc.MissingEriFxRate endD distD comm isinCode _) -> do
            assertEqual "Period end date" (fromGregorian 2023 6 30) endD
            assertEqual "Distribution date" (fromGregorian 2023 12 30) distD
            assertEqual "Commodity" "WLDS" comm
            assertEqual "ISIN" "IE00BF4RFH31" isinCode
          other -> assertFailure $ "Expected MissingEriFxRate, got: " ++ show other,
      testCase "End-of-day boundary & 30-day B&B across period end (SI 2009/3001 reg 94(3A))" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "commodity 1,000.00 FUND_A  ; isin: IE0000000001",
                "commodity 1,000.00 FUND_B  ; isin: IE0000000002",
                "commodity 1,000.00 FUND_C  ; isin: IE0000000003",
                "",
                "; FUND_A: bought ON period end -> held at end of day -> gets ERI",
                "2023-06-30 Buy on period end",
                "  assets:broker    100 FUND_A @ £10",
                "  assets:cash     -£1000",
                "",
                "; FUND_B: sold ON period end (no rebuy) -> 0 held at end of day -> no ERI",
                "2023-01-10 Buy FUND_B",
                "  assets:broker    100 FUND_B @ £10",
                "  assets:cash     -£1000",
                "2023-06-30 Sell all FUND_B on period end",
                "  assets:broker   -100 FUND_B @ £12",
                "  assets:cash      £1200",
                "",
                "; FUND_C: sold 10 days before period end and rebought 5 days after (30-day B&B)",
                "; Units remain in S104 pool across 2023-06-30 -> receive reg 94(3A) ERI uplift",
                "2023-01-10 Buy FUND_C",
                "  assets:broker    100 FUND_C @ £10",
                "  assets:cash     -£1000",
                "2023-06-20 Sell FUND_C before period end",
                "  assets:broker   -100 FUND_C @ £12",
                "  assets:cash      £1200",
                "2023-07-05 Rebuy FUND_C within 30 days",
                "  assets:broker    100 FUND_C @ £11.50",
                "  assets:cash     -£1150"
              ]
        let eris =
              [ Lib.EriRecord "IE0000000001" (fromGregorian 2023 6 30) "GBP" (1 / 2),
                Lib.EriRecord "IE0000000002" (fromGregorian 2023 6 30) "GBP" (1 / 2),
                Lib.EriRecord "IE0000000003" (fromGregorian 2023 6 30) "GBP" (1 / 2)
              ]
            ep = Lib.extractJournalPortfolioWithEri defaultOptions eris journal
        case Calc.calculatePortfolioCgtWithEri ep.resolvedCommodities ep.resolvedEris ep.rows of
          Left err -> assertFailure (Calc.formatCalcError err)
          Right report -> do
            assertEqual
              "Only FUND_A and FUND_C receive ERI (FUND_B sold on period end)"
              [("FUND_A", 50), ("FUND_C", 50)]
              [(e.commodity, e.totalEri) | e <- report.eriEvents]
            assertEqual
              "FUND_A and FUND_C S104 pools both uplifted to £1,050; FUND_B empty"
              [ ("FUND_A", Calc.S104Pool 100 1050),
                ("FUND_B", Calc.emptyPool),
                ("FUND_C", Calc.S104Pool 100 1050)
              ]
              report.finalPools,
      testCase "Renders orphan ERI section when ERI occurs in a tax year without disposals" $ do
        journal <-
          readJournal'' $
            T.unlines
              [ "commodity 1,000.00 VANGMSI  ; isin: IE00B3X1LS57",
                "2023-06-01 Buy and hold VANGMSI",
                "  assets:broker    100 VANGMSI @ £200",
                "  assets:cash     -£20000"
              ]
        let eris = [Lib.EriRecord "IE00B3X1LS57" (fromGregorian 2023 12 31) "GBP" (5217 / 100000)]
            ep = Lib.extractJournalPortfolioWithEri defaultOptions eris journal
        case ReportText.renderPortfolioTextReportWithDetails ep.resolvedCommodities "£" ep.valuations ep.resolvedEris ep.rows of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Shows orphan ERI header" (T.isInfixOf "Excess Reported Income (in tax years without disposals):" txt)
            assertBool "Groups under distribution tax year 2024/25" (T.isInfixOf "Tax Year 2024/25:" txt)
            assertBool "Shows uplifted final pool cost £20,005.22" (T.isInfixOf "100 VANGMSI (cost £20,005.22)" txt),
      testCase "resolveEriFiles combines baked-in default, --no-eri, and explicit --eri-file flags" $ do
        assertEqual "Nothing + no explicit -> []" [] (Lib.resolveEriFiles Nothing False [])
        assertEqual "Nothing + explicit -> explicit" ["a.csv"] (Lib.resolveEriFiles Nothing False ["a.csv"])
        assertEqual "Default + no explicit -> [default]" ["/baked"] (Lib.resolveEriFiles (Just "/baked") False [])
        assertEqual "Default + explicit -> default then explicit" ["/baked", "a.csv"] (Lib.resolveEriFiles (Just "/baked") False ["a.csv"])
        assertEqual "--no-eri drops baked-in default" [] (Lib.resolveEriFiles (Just "/baked") True [])
        assertEqual "--no-eri keeps explicit --eri-file paths" ["a.csv"] (Lib.resolveEriFiles (Just "/baked") True ["a.csv"]),
      testCase "CLI parser accepts repeatable --eri-file and --no-eri flags" $ do
        case execParserPure defaultPrefs cliParserInfo ["--eri-file", "a.csv", "--eri-file", "eri-dir"] of
          Success opts ->
            assertEqual
              "Appends explicit ERI paths after any baked-in default"
              (maybeToList Lib.defaultEriDir ++ ["a.csv", "eri-dir"])
              opts.eriFiles
          other -> assertFailure $ "Expected CLI parse success, got: " ++ show (void other)
        case execParserPure defaultPrefs cliParserInfo ["--no-eri"] of
          Success opts -> assertEqual "--no-eri clears default ERI directory" [] opts.eriFiles
          other -> assertFailure $ "Expected CLI parse success, got: " ++ show (void other)
        case execParserPure defaultPrefs cliParserInfo ["--no-eri", "--eri-file", "custom.csv"] of
          Success opts -> assertEqual "--no-eri with --eri-file keeps only explicit file" ["custom.csv"] opts.eriFiles
          other -> assertFailure $ "Expected CLI parse success, got: " ++ show (void other)
    ]

testEri :: TestTree
testEri =
  testGroup
    "Excess Reported Income (ERI)"
    [ testEriParsing,
      testEriCalculation
    ]
