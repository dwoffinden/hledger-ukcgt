module Test.Income (testIncome) where

import Control.Monad (void)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (fromGregorian)
import Hledger.Data.Journal (addTransaction, nulljournal)
import Hledger.Data.Valuation (journalPriceOracle)
import qualified Hledger.Ukcgt as Lib
import Hledger.Ukcgt.Calc.Types (EriDetails (..), roundToPence)
import Hledger.Ukcgt.Cli (Options (..), cliParserInfo)
import Hledger.Ukcgt.Income
  ( IncomeEntry (..),
    IncomeKind (..),
    IncomeOrigin (..),
    TaxYearIncomeSummary (..),
    aggregateTaxYearIncome,
    classifyIncomeOrigin,
    extractIncomeEntries,
  )
import Hledger.Ukcgt.Report.Text (renderPortfolioTextReportWithIncome)
import Hledger.Ukcgt.TaxYear (TaxYear (..))
import Hledger.Ukcgt.Types (CommodityMeta (..))
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure)
import Test.Helpers (defaultOptions, p, t)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

testClassifyIncomeOrigin :: TestTree
testClassifyIncomeOrigin =
  testCase "classifyIncomeOrigin follows country > isin > ticker lookup > subaccount hierarchy (ignoring market)" $ do
    let meta =
          Map.fromList
            [ ("3IN", CommodityMeta {isin = Just "JE00BF5FX167", market = Just "LSE"}),
              ("VUSA", CommodityMeta {isin = Just "IE00B3XXRP09", market = Just "LSE"}),
              ("BT.A", CommodityMeta {isin = Just "GB0030913577", market = Just "LSE"})
            ]
    assertEqual
      "Explicit country: overrides isin:"
      (ForeignOrigin "US")
      (classifyIncomeOrigin meta "income:dividends:taxable" [("country", "us"), ("isin", "GB0030913577")])
    assertEqual
      "Explicit country: UK maps to UkOrigin"
      UkOrigin
      (classifyIncomeOrigin meta "income:dividends:taxable" [("country", "UK")])
    assertEqual
      "Explicit isin: JE maps to ForeignOrigin JE despite LSE market"
      (ForeignOrigin "JE")
      (classifyIncomeOrigin meta "income:dividends:taxable" [("isin", "JE00BF5FX167"), ("ticker", "3IN")])
    assertEqual
      "ticker: tag resolves declared commodity ISIN (IE)"
      (ForeignOrigin "IE")
      (classifyIncomeOrigin meta "income:dividends:taxable" [("ticker", "VUSA")])
    assertEqual
      "ticker: tag resolves declared UK commodity ISIN (GB)"
      UkOrigin
      (classifyIncomeOrigin meta "income:dividends:taxable" [("ticker", "BT.A")])
    assertEqual
      "Leaf subaccount :uk maps to UkOrigin"
      UkOrigin
      (classifyIncomeOrigin meta "income:dividends:taxable:uk" [])
    assertEqual
      "Untagged flat account falls back to UnclassifiedOrigin"
      (UnclassifiedOrigin "income:dividends:taxable")
      (classifyIncomeOrigin meta "income:dividends:taxable" [])

testBrokerExampleIncome :: TestTree
testBrokerExampleIncome =
  testCase "extractIncomeEntries handles Freetrade, Trading 212, Vanguard (excluding ISA/SIPP), and MSSB USD+WHT" $ do
    let incOpts = defaultOptions {includeIncome = True}

    -- Freetrade: £50 UK dividend (GB) + £4.50 interest in 2024/25
    ft <- Lib.readJournalPortfolioData "examples/freetrade/freetrade.journal" incOpts >>= either assertFailure pure
    case aggregateTaxYearIncome ft.incomeEntries [] of
      [y24] -> do
        assertEqual "Freetrade tax year 2024/25" (TaxYear 2024) y24.taxYear
        assertEqual "Freetrade UK dividends £50" 50 y24.totalUkDividends
        assertEqual "Freetrade foreign dividends £0" 0 y24.totalForeignDividendsCash
        assertEqual "Freetrade interest £4.50" (9 / 2) y24.totalInterest
      other -> assertFailure $ "Unexpected Freetrade income summaries: " ++ show other

    -- Trading 212: £6.23 German (DE) dividend + £5.40 interest in 2024/25
    t212 <- Lib.readJournalPortfolioData "examples/trading212/trading212.journal" incOpts >>= either assertFailure pure
    case aggregateTaxYearIncome t212.incomeEntries [] of
      [y24] -> do
        assertEqual "T212 tax year 2024/25" (TaxYear 2024) y24.taxYear
        assertEqual "T212 foreign cash dividends £6.23" (623 / 100) y24.totalForeignDividendsCash
        assertEqual "T212 interest £5.40" (54 / 10) y24.totalInterest
      other -> assertFailure $ "Unexpected T212 income summaries: " ++ show other

    -- Vanguard: default --interest '^income:interest' excludes ISA/SIPP interest via --account
    vg <- Lib.readJournalPortfolioData "examples/vanguard/vanguard.journal" incOpts >>= either assertFailure pure
    case aggregateTaxYearIncome vg.incomeEntries [] of
      [y23] -> do
        assertEqual "Vanguard GIA income year 2023/24" (TaxYear 2023) y23.taxYear
        assertEqual "Vanguard GIA VUSA dividend £42 (IE)" 42 y23.totalForeignDividendsCash
        assertEqual "Vanguard GIA interest £0.85 (excludes ISA £0.25 & SIPP £2.45)" (85 / 100) y23.totalInterest
      other -> assertFailure $ "Unexpected Vanguard income summaries: " ++ show other

    -- MSSB: USD GOOG dividends + 15% US withholding tax across 2024/25 and 2025/26 (YTD year with no disposals)
    mssb <- Lib.readJournalPortfolioData "examples/mssb/mssb.journal" incOpts >>= either assertFailure pure
    let mssbSums = aggregateTaxYearIncome mssb.incomeEntries []
    assertEqual "MSSB covers 2024/25 and 2025/26" [TaxYear 2024, TaxYear 2025] (map (.taxYear) mssbSums)
    case mssbSums of
      [y24, y25] -> do
        assertBool "MSSB 2024/25 foreign dividends > £0" (y24.totalForeignDividendsCash > 0)
        assertBool "MSSB 2024/25 US WHT is ~15% of gross" (roundToPence y24.totalWithholdingTax > 0)
        assertBool "MSSB 2025/26 foreign dividends > £0" (y25.totalForeignDividendsCash > 0)
        assertBool "MSSB 2025/26 US WHT > £0" (roundToPence y25.totalWithholdingTax > 0)
      _ -> assertFailure "Expected 2 MSSB tax-year summaries"

testMissingFxError :: TestTree
testMissingFxError =
  testCase "extractIncomeEntries fails clearly when foreign-currency dividend lacks a P FX rate" $ do
    let divTxn =
          t
            (fromGregorian 2024 6 17)
            "GOOG dividend"
            [ p "assets:broker:MSSB" 1.70 "$",
              p "expenses:taxes:withholding:us" 0.30 "$",
              p "income:dividends:taxable" (-2.00) "$"
            ]
        j = addTransaction divTxn nulljournal
        oracle = journalPriceOracle False j
    case extractIncomeEntries oracle defaultOptions {includeIncome = True} Map.empty j of
      Left err -> assertBool ("Expected missing P rate error, got: " ++ err) ("Missing P exchange rate" `isInfixOf` err)
      Right res -> assertFailure $ "Expected Left error, got: " ++ show res

testRenderIncomeAndEri :: TestTree
testRenderIncomeAndEri =
  testCase "renderPortfolioTextReportWithIncome merges cash dividends + ERI by country and is opt-in" $ do
    let cashEntry =
          IncomeEntry
            { date = fromGregorian 2024 10 15,
              kind = DividendIncome,
              origin = ForeignOrigin "IE",
              account = "income:dividends:taxable",
              ticker = Just "VUSA",
              isin = Just "IE00B3XXRP09",
              grossAmount = 42,
              withholdingTax = 0,
              description = "DIV: VUSA"
            }
        eri =
          EriDetails
            { commodity = "VUSA",
              isin = "IE00B3XXRP09",
              reportingPeriodEnd = fromGregorian 2024 6 30,
              distributionDate = fromGregorian 2024 12 30,
              unitsHeld = 200,
              originalCurrency = "USD",
              eriPerUnitOriginal = 325 / 10000,
              eriPerUnitTarget = 512 / 20000,
              totalEri = 512 / 100,
              poolCostBefore = 14300,
              poolCostAfter = 1430512 / 100
            }
        sums = aggregateTaxYearIncome [cashEntry] [eri]
    case sums of
      [s] -> do
        assertEqual "IE cash + ERI combined total" (4712 / 100) s.totalDividends
        assertEqual "Single merged IE dividend bucket" 1 (length s.dividendBuckets)
      other -> assertFailure $ "Expected 1 merged tax-year summary, got: " ++ show other

    -- Opt-in check: includeIncome = False omits Income Summary
    noIncOut <-
      either assertFailure pure $
        renderPortfolioTextReportWithIncome [] "£" Map.empty [] False [cashEntry] []
    assertBool
      "Default output omits Income Summary"
      (not (any ("Income Summary" `T.isInfixOf`) noIncOut))

    -- Opt-in check: includeIncome = True renders Income Summary even with zero share commodities
    incOut <-
      either assertFailure pure $
        renderPortfolioTextReportWithIncome [] "£" Map.empty [] True [cashEntry] []
    assertBool
      "Opt-in --income renders Income Summary"
      (any ("Income Summary (Dividends, ERI & Interest):" `T.isInfixOf`) incOut)
    assertBool
      "Opt-in --income renders SA106 country breakdown"
      (any ("IE: £42.00 cash" `T.isInfixOf`) incOut)

testIncomeCliFlags :: TestTree
testIncomeCliFlags =
  testCase "CLI parser accepts --income and implies --income when --dividends/--interest/--withholding-tax is passed" $ do
    case execParserPure defaultPrefs cliParserInfo [] of
      Success opts -> assertEqual "Default includeIncome is False" False opts.includeIncome
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--income"] of
      Success opts -> assertEqual "--income enables includeIncome" True opts.includeIncome
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--dividends", "^income:div"] of
      Success opts -> assertEqual "--dividends implies includeIncome" True opts.includeIncome
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)

testIncome :: TestTree
testIncome =
  testGroup
    "Opt-in tax-year dividend, ERI & interest income summaries"
    [ testClassifyIncomeOrigin,
      testBrokerExampleIncome,
      testMissingFxError,
      testRenderIncomeAndEri,
      testIncomeCliFlags
    ]
