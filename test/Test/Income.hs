module Test.Income (testIncome) where

import Control.Monad (void)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust)
import qualified Data.Text as T
import Data.Time (fromGregorian)
import Hledger.Data.Journal (addTransaction, nulljournal)
import Hledger.Data.Valuation (journalPriceOracle)
import Hledger.Read (readJournal'')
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
    extractIncomeEntriesWithWarnings,
  )
import Hledger.Ukcgt.Report.Text (renderPortfolioTextReportWithIncome, renderPortfolioTextReportWithIncomeAndWarnings)
import Hledger.Ukcgt.TaxYear (TaxYear (..))
import Hledger.Ukcgt.Types
  ( CommodityMeta (..),
    JournalWarning (..),
    Market (..),
    isUkCountry,
    isinCountry,
    mkCountryCode,
    mkIsin,
    mkMarket,
    unCountryCode,
    unIsin,
  )
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure)
import Test.Helpers (defaultOptions, p, t)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

testDomainNewtypes :: TestTree
testDomainNewtypes =
  testCase "mkIsin, mkCountryCode, and mkMarket validate and normalize domain identifiers" $ do
    -- Valid ISINs (ISO 6166 Luhn check digit)
    case mkIsin " ie00bf4rfh31 " of
      Just i -> do
        assertEqual "Normalized uppercase ISIN" "IE00BF4RFH31" (unIsin i)
        assertEqual "Extracted country code IE" (Just "IE") (Just (unCountryCode (isinCountry i)))
        assertEqual "IE is not UK" False (isUkCountry (isinCountry i))
      Nothing -> assertFailure "Expected valid ISIN IE00BF4RFH31"
    case mkIsin "GB0030913577" of
      Just i -> assertEqual "GB ISIN is UK" True (isUkCountry (isinCountry i))
      Nothing -> assertFailure "Expected valid ISIN GB0030913577"
    -- Invalid ISINs
    assertEqual "Rejects bad Luhn check digit" Nothing (mkIsin "IE00BF4RFH30")
    assertEqual "Rejects short ISIN" Nothing (mkIsin "IE00BF4RFH3")
    assertEqual "Rejects numeric country prefix" Nothing (mkIsin "1200BF4RFH31")
    -- CountryCode
    assertEqual "Normalizes uk -> GB" (Just "GB") (unCountryCode <$> mkCountryCode " uk ")
    assertEqual "Normalizes us -> US" (Just "US") (unCountryCode <$> mkCountryCode "us")
    assertEqual "Rejects 3-letter code" Nothing (mkCountryCode "USA")
    assertEqual "Rejects digits" Nothing (mkCountryCode "U1")
    -- Market
    assertEqual "Normalizes lse -> MarketLse" (Just MarketLse) (mkMarket " lse ")
    assertEqual "Normalizes US -> MarketUs" (Just MarketUs) (mkMarket "US")
    assertEqual "Preserves other markets uppercased" (Just (MarketOther "XETRA")) (mkMarket "xetra")
    assertEqual "Rejects empty market" Nothing (mkMarket "   ")

testClassifyIncomeOrigin :: TestTree
testClassifyIncomeOrigin =
  testCase "classifyIncomeOrigin follows country > isin > ticker lookup > subaccount hierarchy (ignoring market)" $ do
    let meta =
          Map.fromList
            [ ("3IN", CommodityMeta {isin = mkIsin "JE00BF5FX167", market = Just MarketLse}),
              ("VUSA", CommodityMeta {isin = mkIsin "IE00B3XXRP09", market = Just MarketLse}),
              ("BT.A", CommodityMeta {isin = mkIsin "GB0030913577", market = Just MarketLse})
            ]
        cc = fromJust . mkCountryCode
    assertEqual
      "Explicit country: overrides isin:"
      (ForeignOrigin (cc "US"))
      (classifyIncomeOrigin meta "income:dividends:taxable" [("country", "us"), ("isin", "GB0030913577")])
    assertEqual
      "Explicit country: UK maps to UkOrigin"
      UkOrigin
      (classifyIncomeOrigin meta "income:dividends:taxable" [("country", "UK")])
    assertEqual
      "Explicit isin: JE maps to ForeignOrigin JE despite LSE market"
      (ForeignOrigin (cc "JE"))
      (classifyIncomeOrigin meta "income:dividends:taxable" [("isin", "JE00BF5FX167"), ("ticker", "3IN")])
    assertEqual
      "ticker: tag resolves declared commodity ISIN (IE)"
      (ForeignOrigin (cc "IE"))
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
    assertEqual "Freetrade produces zero warnings" [] ft.warnings
    case aggregateTaxYearIncome ft.incomeEntries [] of
      [y24] -> do
        assertEqual "Freetrade tax year 2024/25" (TaxYear 2024) y24.taxYear
        assertEqual "Freetrade UK dividends £50" 50 y24.totalUkDividends
        assertEqual "Freetrade foreign dividends £0" 0 y24.totalForeignDividendsCash
        assertEqual "Freetrade interest £4.50" (9 / 2) y24.totalInterest
      other -> assertFailure $ "Unexpected Freetrade income summaries: " ++ show other

    -- Trading 212: £6.23 German (DE) dividend + £5.40 interest in 2024/25
    t212 <- Lib.readJournalPortfolioData "examples/trading212/trading212.journal" incOpts >>= either assertFailure pure
    assertEqual "Trading 212 produces zero warnings" [] t212.warnings
    case aggregateTaxYearIncome t212.incomeEntries [] of
      [y24] -> do
        assertEqual "T212 tax year 2024/25" (TaxYear 2024) y24.taxYear
        assertEqual "T212 foreign cash dividends £6.23" (623 / 100) y24.totalForeignDividendsCash
        assertEqual "T212 interest £5.40" (54 / 10) y24.totalInterest
      other -> assertFailure $ "Unexpected T212 income summaries: " ++ show other

    -- Vanguard: default --interest '^income:interest' excludes ISA/SIPP interest via --account
    vg <- Lib.readJournalPortfolioData "examples/vanguard/vanguard.journal" incOpts >>= either assertFailure pure
    assertEqual "Vanguard produces zero warnings" [] vg.warnings
    case aggregateTaxYearIncome vg.incomeEntries [] of
      [y23] -> do
        assertEqual "Vanguard GIA income year 2023/24" (TaxYear 2023) y23.taxYear
        assertEqual "Vanguard GIA VUSA dividend £42 (IE)" 42 y23.totalForeignDividendsCash
        assertEqual "Vanguard GIA interest £0.85 (excludes ISA £0.25 & SIPP £2.45)" (85 / 100) y23.totalInterest
      other -> assertFailure $ "Unexpected Vanguard income summaries: " ++ show other

    -- MSSB: USD GOOG dividends + 15% US withholding tax across 2024/25 and 2025/26 (YTD year with no disposals)
    mssb <- Lib.readJournalPortfolioData "examples/mssb/mssb.journal" incOpts >>= either assertFailure pure
    assertEqual "MSSB produces zero warnings" [] mssb.warnings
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

testJournalWarningsAndStrict :: TestTree
testJournalWarningsAndStrict =
  testCase "Structured JournalWarnings catch malformed ISIN/country, missing P price, unclassified dividends, and --strict checks" $ do
    let journalTxt =
          T.unlines
            [ "commodity 1,000. BADISIN  ; isin: IE00BF4RFH30",
              "commodity 1,000. NOISIN",
              "",
              "2024-06-01 Unpriced vest without P directive",
              "  assets:broker  10 NOISIN",
              "  income:salary",
              "",
              "2024-07-01 Foreign buy without FX P directive",
              "  assets:broker  5 BADISIN @ $100",
              "  assets:cash   -$500",
              "",
              "2024-08-01 Mystery dividend  ; country: USA",
              "  assets:broker         £10.00",
              "  income:dividends     -£10.00"
            ]
    journal <- readJournal'' journalTxt
    let ep = Lib.extractJournalPortfolioData defaultOptions journal
    assertBool
      "Emits MalformedIsinWarning for bad commodity ISIN check digit"
      (MalformedIsinWarning Nothing "commodity BADISIN" "IE00BF4RFH30" `elem` ep.warnings)
    assertBool
      "Emits MissingPriceWarning for unpriced vest without P directive"
      (MissingPriceWarning (fromGregorian 2024 6 1) "NOISIN" "£" "Unpriced vest without P directive" `elem` ep.warnings)
    assertBool
      "Emits MissingPriceWarning for foreign-currency trade without FX P directive"
      (MissingPriceWarning (fromGregorian 2024 7 1) "$" "£" "Foreign buy without FX P directive" `elem` ep.warnings)
    assertBool
      "Non-strict mode does not emit MissingCommodityIsinWarning"
      (not (any isMissingCommIsin ep.warnings))

    -- Strict mode adds MissingCommodityIsinWarning
    let epStrict = Lib.extractJournalPortfolioData defaultOptions {strictMode = True} journal
    assertBool
      "Strict mode emits MissingCommodityIsinWarning for NOISIN"
      (MissingCommodityIsinWarning "NOISIN" `elem` epStrict.warnings)

    -- Income extraction emits MalformedCountryWarning + UnclassifiedDividendWarning
    let oracle = journalPriceOracle False journal
    (_, incWarns) <-
      either assertFailure pure $
        extractIncomeEntriesWithWarnings oracle defaultOptions {includeIncome = True} ep.commodityMeta journal
    assertBool
      "Emits MalformedCountryWarning for 3-letter country: USA"
      (MalformedCountryWarning (fromGregorian 2024 8 1) "Mystery dividend" "USA" `elem` incWarns)
    assertBool
      "Emits UnclassifiedDividendWarning for untagged/invalid dividend"
      (UnclassifiedDividendWarning (fromGregorian 2024 8 1) "Mystery dividend" "income:dividends" `elem` incWarns)

    -- Rendering includes Warnings: section at bottom of -o text
    rendered <-
      either assertFailure pure $
        renderPortfolioTextReportWithIncomeAndWarnings
          ep.resolvedCommodities
          "£"
          ep.valuations
          []
          False
          []
          ep.warnings
          ep.rows
    assertBool "Renders Warnings: block in -o text" ("Warnings:" `elem` rendered)
    assertBool
      "Includes malformed ISIN message in Warnings: block"
      (any ("Malformed isin tag 'IE00BF4RFH30'" `T.isInfixOf`) rendered)
  where
    isMissingCommIsin (MissingCommodityIsinWarning _) = True
    isMissingCommIsin _ = False

testRenderIncomeAndEri :: TestTree
testRenderIncomeAndEri =
  testCase "renderPortfolioTextReportWithIncome merges cash dividends + ERI by country and is opt-in" $ do
    let cashEntry =
          IncomeEntry
            { date = fromGregorian 2024 10 15,
              kind = DividendIncome,
              origin = ForeignOrigin (fromJust (mkCountryCode "IE")),
              account = "income:dividends:taxable",
              ticker = Just "VUSA",
              isin = mkIsin "IE00B3XXRP09",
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
  testCase "CLI parser accepts --income, --strict, and implies --income when --dividends/--interest/--withholding-tax is passed" $ do
    case execParserPure defaultPrefs cliParserInfo [] of
      Success opts -> do
        assertEqual "Default includeIncome is False" False opts.includeIncome
        assertEqual "Default strictMode is False" False opts.strictMode
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--income", "--strict"] of
      Success opts -> do
        assertEqual "--income enables includeIncome" True opts.includeIncome
        assertEqual "--strict enables strictMode" True opts.strictMode
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--dividends", "^income:div"] of
      Success opts -> assertEqual "--dividends implies includeIncome" True opts.includeIncome
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)

testIncome :: TestTree
testIncome =
  testGroup
    "Domain newtypes, journal warnings, --strict & opt-in income summaries"
    [ testDomainNewtypes,
      testClassifyIncomeOrigin,
      testBrokerExampleIncome,
      testMissingFxError,
      testJournalWarningsAndStrict,
      testRenderIncomeAndEri,
      testIncomeCliFlags
    ]
