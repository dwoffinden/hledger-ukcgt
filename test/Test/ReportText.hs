{-# LANGUAGE OverloadedStrings #-}

module Test.ReportText (testReportText) where

import Control.Exception (bracket)
import Control.Monad (void)
import Control.Monad.Trans.Except (runExceptT)
import qualified Data.ByteString.Lazy as BL
import Data.Containers.ListUtils (nubOrd)
import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (fromGregorian)
import Hledger.Data.Journal (journalPostingsAddAccountTags)
import Hledger.Data.Valuation (journalPriceOracle)
import Hledger.Read (readJournal'', readJournalFile)
import Hledger.Read.InputOptions (definputopts)
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import Hledger.Ukcgt.Cli (cliParserInfo)
import Hledger.Ukcgt.Income (extractIncomeEntriesWithWarnings)
import qualified Hledger.Ukcgt.Report.Text as ReportText
import Hledger.Ukcgt.Types (JournalWarning (..))
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (stdout)
import Test.Helpers (defaultOptions, mkRestructuringRow, mkTradeRow, withMockedOutput)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsStringDiff)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Printf (printf)

testReportText :: TestTree
testReportText =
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
            normFull = T.unwords (T.words fullText)
        assertBool "Header mentions commodity" (T.isInfixOf "UK Capital Gains Tax Report: ACME" fullText)
        assertBool "Contains multi-year overview table" (T.isInfixOf "Overview Across Tax Years:" fullText)
        assertBool "Contains 2021/22 header" (T.isInfixOf "=== Tax Year 2021/22 (2021-04-06 to 2022-04-05) ===" fullText)
        assertBool
          "Contains cross-year B&B closing pool note"
          (T.isInfixOf "(held on 2022-04-05: 500 ACME; 2000 ACME matched via B&B after 5 April)" fullText)
        assertBool
          "Contains B&B piece with per-share rate"
          (T.isInfixOf "30-day B&B (2022-04-07): 2000 ACME (cost £6,790.00) [@ £3.40/share]" fullText)
        assertBool "Contains SA108 Box 23-27 tags" (all (`T.isInfixOf` fullText) ["[Box 23]", "[Box 24]", "[Box 25]", "[Box 26]", "[Box 27]"])
        assertBool "Separates SA108 Summary from Tax Summary & Closing Pools" (T.isInfixOf "SA108 Summary:" fullText && T.isInfixOf "Tax Summary & Closing Pools:" fullText)
        assertBool "Contains AEA £12,300" (T.isInfixOf "Annual Exempt Amount: £12,300.00" normFull)
        assertBool "Contains single-commodity footnote" (T.isInfixOf "(* assuming no other chargeable disposals or losses)" fullText)
        assertBool
          "Contains final S104 pool with per-share rate"
          (T.isInfixOf "Final Section 104 pool: 300 ACME (cost £444.00) [@ £1.48/share]" fullText)
        let (beforeSummary, _) = T.breakOn "SA108 Summary:" fullText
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
        let buyOnly = [mkTradeRow (fromGregorian 2024 6 1) Lib.Buy "GOOG" 10 1000 5]
        case ReportText.renderTextReport "GOOG" "£" buyOnly of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Notes no disposals" (T.isInfixOf "No disposals recorded." txt)
            assertBool "Omits multi-year overview when 0 disposal years" (not (T.isInfixOf "Overview Across Tax Years:" txt))
            assertBool "Shows final pool" (T.isInfixOf "Final Section 104 pool: 10 GOOG (cost £1,005.00) [@ £100.50/share]" txt)
        let sellUsd = buyOnly ++ [mkTradeRow (fromGregorian 2024 7 1) Lib.Sell "GOOG" 5 750 0]
        case ReportText.renderTextReport "GOOG" "$" sellUsd of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool "Omits multi-year overview on single tax year" (not (T.isInfixOf "Overview Across Tax Years:" txt))
            assertBool "Uses generic Capital Gains Summary heading for non-GBP" (T.isInfixOf "Capital Gains Summary:" txt && not (T.isInfixOf "[Box " txt))
            assertBool
              "Marks AEA n/a for non-GBP currency"
              (T.isInfixOf "Annual Exempt Amount: n/a (target currency is not GBP/£)" txt)
        let badSell = [mkTradeRow (fromGregorian 2024 7 1) Lib.Sell "GOOG" 5 750 0]
        case ReportText.renderTextReport "GOOG" "£" badSell of
          Left err -> assertBool "Mentions insufficient shares" ("cannot match" `T.isInfixOf` T.pack err)
          Right _ -> assertFailure "Expected Left error on oversell",
      testCase "renderTextReport renders 2024/25 Budget rate split, corporate actions, loss note, and rounding note" $ do
        let rows2024Split =
              [ mkTradeRow (fromGregorian 2023 5 1) Lib.Buy "GOOG" 10 1000 0,
                mkRestructuringRow (fromGregorian 2023 7 1) "GOOG" 10 20,
                mkRestructuringRow (fromGregorian 2024 5 1) "GOOG" 20 10,
                mkTradeRow (fromGregorian 2024 10 29) Lib.Sell "GOOG" 2 300 0,
                mkTradeRow (fromGregorian 2024 10 30) Lib.Sell "GOOG" 3 600 0,
                mkTradeRow (fromGregorian 2025 4 5) Lib.Sell "GOOG" 5 400 0
              ]
        case ReportText.renderTextReport "GOOG" "£" rows2024Split of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
                norm = T.unwords (T.words txt)
            assertBool "Shows pre-Budget 2024/25 gains" (T.isInfixOf "to 29 Oct 2024: £100.00 (pre-Budget rate period)" norm)
            assertBool "Shows post-Budget 2024/25 gains with Box 51" (T.isInfixOf "from 30 Oct 2024: £300.00 (post-Budget rate period) [Box 51]" norm)
            assertBool "Shows pre-Budget 2024/25 losses" (T.isInfixOf "to 29 Oct 2024: £0.00 (pre-Budget rate period)" norm)
            assertBool "Shows post-Budget 2024/25 losses with Box 51" (T.isInfixOf "from 30 Oct 2024: £100.00 (post-Budget rate period) [Box 51]" norm)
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
        let rowsDriftAndLoss =
              [ mkTradeRow (fromGregorian 2023 6 1) Lib.Buy "GOOG" 3 10 0,
                mkTradeRow (fromGregorian 2023 7 1) Lib.Sell "GOOG" 1 3.337 0,
                mkTradeRow (fromGregorian 2023 7 2) Lib.Sell "GOOG" 1 3.337 0,
                mkTradeRow (fromGregorian 2024 6 1) Lib.Sell "GOOG" 1 1 0
              ]
        case ReportText.renderTextReport "GOOG" "£" rowsDriftAndLoss of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool
              "Shows penny-rounding drift note when rounded disposal sums differ from exact total"
              (T.isInfixOf "(Note: year totals sum exact unrounded figures before rounding to pence)" txt)
            assertBool
              "Shows loss carry-forward note on net-loss year"
              (T.isInfixOf "(Net loss of £2.33 available to claim/carry forward; prior-year losses are not deducted above)" txt)
        let rowsHighProceeds =
              [ mkTradeRow (fromGregorian 2022 5 1) Lib.Buy "VWRP" 500 49500 0,
                mkTradeRow (fromGregorian 2022 6 1) Lib.Sell "VWRP" 500 50000 0,
                mkTradeRow (fromGregorian 2024 5 1) Lib.Buy "VWRP" 500 54000 0,
                mkTradeRow (fromGregorian 2024 6 1) Lib.Sell "VWRP" 500 55000 0
              ]
        case ReportText.renderTextReport "VWRP" "£" rowsHighProceeds of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool
              "Notes pre-2023/24 4x AEA (£49,200) proceeds reporting threshold when taxable gain is £0"
              (T.isInfixOf "disposal proceeds exceed £49,200.00 (4x AEA)" txt)
            assertBool
              "Notes 2023/24+ £50,000 proceeds reporting threshold when taxable gain is £0"
              (T.isInfixOf "disposal proceeds exceed £50,000.00" txt),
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
        case ReportText.renderPortfolioTextReport comms "£" rows of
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
        case ReportText.renderPortfolioTextReport manyComms "£" rows of
          Left err -> assertFailure err
          Right ls -> do
            let headerChunk = take 5 ls
            assertBool "All header lines fit within 80 columns" (all (\l -> T.length l <= 80) headerChunk)
            assertBool "Wraps onto indented continuation line" (any (T.isPrefixOf "  TICKER") ls)
            let txt = T.unlines ls
            assertBool "Final pools shows remaining TICKER02" (T.isInfixOf "Final Section 104 pools:\n  - 5 TICKER02" txt)
            assertBool "Final pools omits depleted TICKER01" (not (T.isInfixOf "  - 0 TICKER01" (snd (T.breakOn "Final Section 104 pools:" txt)))),
      testCase "Displays market value and unrealised gain/loss from P directives (and guards pre-split stale P)" $ do
        -- 1. Single-commodity with 2-hop USD -> GBP P directives
        singleJournal <-
          readJournal'' $
            T.unlines
              [ "2024-06-01 Buy GOOG",
                "  assets:broker  10 GOOG @ £100",
                "  assets:cash    -£1000",
                "P 2025-11-14 GOOG $200",
                "P 2025-11-16 $ £0.75"
              ]
        let (sComms, sRows, sVals) = Lib.extractJournalPortfolioWithPrices defaultOptions singleJournal
        case ReportText.renderPortfolioTextReportWithPrices sComms "£" sVals sRows of
          Left err -> assertFailure err
          Right ls -> do
            let txt = T.unlines ls
            assertBool
              "Single-commodity shows market value (£1,500) and unrealised gain (+£500)"
              (T.isInfixOf "Market value: £1,500.00 [@ £150.00/share on 2025-11-14] | Unrealised gain/loss: +£500.00" txt)

        -- 2. Stale pre-split P directive before a subsequent stock split is ignored
        staleSplitJournal <-
          readJournal'' $
            T.unlines
              [ "2022-06-01 Buy GOOG",
                "  assets:broker  1 GOOG @ £2000",
                "  assets:cash    -£2000",
                "P 2022-06-15 GOOG £2100",
                "2022-07-18 20-for-1 split",
                "  assets:broker  19 GOOG =* 20 GOOG",
                "  equity:splits"
              ]
        let (_, _, staleVals) = Lib.extractJournalPortfolioWithPrices defaultOptions staleSplitJournal
        assertBool "Pre-split P directive omitted after unpriced split" (null staleVals)

        -- 3. Multi-commodity portfolio mixing priced gain, priced loss, and unpriced holding
        multiJournal <-
          readJournal'' $
            T.unlines
              [ "2024-06-01 Buy portfolio",
                "  assets:broker  10 GOOG @ £100",
                "  assets:broker  100 LLOY @ £1.00",
                "  assets:broker  50 MONZO @ £8.00",
                "  assets:cash    -£1500",
                "P 2025-11-15 GOOG £140",
                "P 2025-11-15 LLOY £0.85"
              ]
        let (mComms, mRows, mVals) = Lib.extractJournalPortfolioWithPrices defaultOptions multiJournal
        case ReportText.renderPortfolioTextReportWithPrices mComms "£" mVals mRows of
          Left err -> assertFailure err
          Right ls -> do
            let norm = T.unwords (T.words (T.unlines ls))
            assertBool "GOOG row shows +£400.00 unrealised" (T.isInfixOf "GOOG 10 £1,000.00 £100.00 £1,400.00 £140.00 (2025-11-15) +£400.00" norm)
            assertBool "LLOY row shows -£15.00 unrealised" (T.isInfixOf "LLOY 100 £100.00 £1.00 £85.00 £0.85 (2025-11-15) -£15.00" norm)
            assertBool "MONZO row shows n/a for unpriced holding" (T.isInfixOf "MONZO 50 £400.00 £8.00 n/a n/a n/a" norm)
            assertBool "Total row sums total cost (£1,500) and priced value (£1,485*) / unrealised (+£385*)" (T.isInfixOf "Total £1,500.00 £1,485.00* +£385.00*" norm)
            assertBool "Footnote lists unpriced MONZO" (T.isInfixOf "(* excludes unpriced holdings: MONZO)" norm),
      testColorAndBoxDrawing,
      testReportGolden
    ]

stripAnsi :: T.Text -> T.Text
stripAnsi txt =
  case T.breakOn "\ESC[" txt of
    (before, rest)
      | T.null rest -> before
      | otherwise ->
          let afterCsi = T.drop 2 rest
              afterParams = T.drop 1 (T.dropWhile (/= 'm') afterCsi)
           in before <> stripAnsi afterParams

testColorAndBoxDrawing :: TestTree
testColorAndBoxDrawing =
  testCase "Unicode horizontal table rules and --color=auto|always|never (respecting NO_COLOR) preserve exact column widths" $ do
    -- CLI parser flags
    case execParserPure defaultPrefs cliParserInfo [] of
      Success opts -> assertEqual "CLI defaults --color to ColorAuto" Lib.ColorAuto opts.colorMode
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--color", "always"] of
      Success opts -> assertEqual "--color always" Lib.ColorAlways opts.colorMode
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--color=never"] of
      Success opts -> assertEqual "--color=never" Lib.ColorNever opts.colorMode
      other -> assertFailure $ "Expected parse success, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--colour=always"] of
      Success opts -> assertEqual "Sneaky --colour=always alias" Lib.ColorAlways opts.colorMode
      other -> assertFailure $ "Expected parse success on --colour, got: " ++ show (void other)
    case execParserPure defaultPrefs cliParserInfo ["--color=rainbow"] of
      Failure _ -> pure ()
      other -> assertFailure $ "Expected parse failure on invalid --color, got: " ++ show (void other)

    -- resolveUseColor honours ColorAlways, ColorNever, and NO_COLOR under ColorAuto
    alwaysCol <- Lib.resolveUseColor stdout Lib.ColorAlways
    neverCol <- Lib.resolveUseColor stdout Lib.ColorNever
    assertEqual "ColorAlways -> True" True alwaysCol
    assertEqual "ColorNever -> False" False neverCol
    noColAuto <-
      bracket
        (lookupEnv "NO_COLOR")
        (maybe (unsetEnv "NO_COLOR") (setEnv "NO_COLOR"))
        (\_ -> setEnv "NO_COLOR" "1" >> Lib.resolveUseColor stdout Lib.ColorAuto)
    assertEqual "NO_COLOR=1 disables ColorAuto" False noColAuto
    noColourAuto <-
      bracket
        (lookupEnv "NO_COLOUR")
        (maybe (unsetEnv "NO_COLOUR") (setEnv "NO_COLOUR"))
        (\_ -> setEnv "NO_COLOUR" "1" >> Lib.resolveUseColor stdout Lib.ColorAuto)
    assertEqual "NO_COLOUR=1 disables ColorAuto" False noColourAuto

    -- Styled vs plain rendering preserves 100% identical visible text & column alignment
    let rows =
          [ mkTradeRow (fromGregorian 2023 5 1) Lib.Buy "GOOG" 10 1000 0,
            mkTradeRow (fromGregorian 2023 7 1) Lib.Sell "GOOG" 4 500 0,
            mkTradeRow (fromGregorian 2024 7 1) Lib.Sell "GOOG" 4 300 0
          ]
        vals = Map.singleton "GOOG" (Calc.MarketValuation (fromGregorian 2025 1 1) 125)
        warns = [MissingCommodityIsinWarning "GOOG"]
    plainLines <-
      either assertFailure pure $
        ReportText.renderPortfolioTextReportStyled False ["GOOG"] "£" vals [] False [] warns rows
    styledLines <-
      either assertFailure pure $
        ReportText.renderPortfolioTextReportStyled True ["GOOG"] "£" vals [] False [] warns rows
    let plainTxt = T.unlines plainLines
        styledTxt = T.unlines styledLines
    assertBool "Plain output contains zero ANSI escape codes" (not ("\ESC[" `T.isInfixOf` plainTxt))
    assertBool "Uses continuous Unicode horizontal table rule (─)" ("──────────" `T.isInfixOf` plainTxt)
    assertBool "Styled output includes FaintIntensity dim (SGR 2)" ("\ESC[2m" `T.isInfixOf` styledTxt)
    assertBool "Styled output includes BoldIntensity (SGR 1)" ("\ESC[1m" `T.isInfixOf` styledTxt)
    assertBool "Styled output includes Dull Green gain accent (SGR 32)" ("\ESC[32m" `T.isInfixOf` styledTxt)
    assertBool "Styled output includes Dull Red loss accent (SGR 31)" ("\ESC[31m" `T.isInfixOf` styledTxt)
    assertBool "Styled output includes Yellow Warnings heading" ("\ESC[1;33m" `T.isInfixOf` styledTxt || "\ESC[33m" `T.isInfixOf` styledTxt)
    assertEqual
      "Stripping ANSI codes from styled output yields character-for-character identical plain lines"
      plainLines
      (map stripAnsi styledLines)

goldenText :: String -> FilePath -> IO T.Text -> TestTree
goldenText name goldenPath action =
  goldenVsStringDiff
    name
    (\ref new -> ["diff", "-u", ref, new])
    goldenPath
    (BL.fromStrict . TE.encodeUtf8 <$> action)

renderFixtureForGolden :: FilePath -> Lib.Options -> [Lib.EriRecord] -> IO T.Text
renderFixtureForGolden path opts eriRecords = do
  jRes <- runExceptT (readJournalFile definputopts path)
  rawJournal <- either fail pure jRes
  let ep = Lib.extractJournalPortfolioWithEri opts eriRecords rawJournal
  (incEntries, incWarns) <-
    if opts.includeIncome
      then do
        let journal = journalPostingsAddAccountTags rawJournal
            oracle = journalPriceOracle False journal
        either fail pure (extractIncomeEntriesWithWarnings oracle opts ep.commodityMeta journal)
      else pure ([], [])
  let allWarns = nubOrd (ep.warnings ++ incWarns)
  ls <-
    either
      fail
      pure
      ( ReportText.renderPortfolioTextReportWithIncomeAndWarnings
          ep.resolvedCommodities
          opts.targetCurrency
          ep.valuations
          ep.resolvedEris
          opts.includeIncome
          incEntries
          allWarns
          ep.rows
      )
  pure (T.unlines ls)

testReportGolden :: TestTree
testReportGolden =
  testGroup
    "Golden full-report snapshots"
    [ goldenText
        "MSSB single-commodity multi-year report (splits, B&B, 2024/25 Budget split, valuations)"
        "test/golden/mssb.txt.golden"
        (renderFixtureForGolden "examples/mssb/mssb.journal" defaultOptions {Lib.commodities = ["GOOG"]} []),
      goldenText
        "GE -> GEHC & GEV multi-commodity spin-off report"
        "test/golden/spinoff-ge.txt.golden"
        (renderFixtureForGolden "test/fixtures/spinoff-ge.journal" defaultOptions []),
      goldenText
        "Offshore reporting fund ERI report (USD WLDS + GBP VANGMSI)"
        "test/golden/eri-offshore-funds.txt.golden"
        ( renderFixtureForGolden
            "test/fixtures/eri-offshore-funds.journal"
            defaultOptions
            [ Lib.EriRecord "IE00BF4RFH31" (fromGregorian 2023 6 30) "USD" (1129 / 10000),
              Lib.EriRecord "IE00B3X1LS57" (fromGregorian 2023 12 31) "GBP" (5217 / 100000)
            ]
        ),
      goldenText
        "Income summary (UK/foreign dividends, ERI, WHT, interest) and journal warnings"
        "test/golden/income-and-warnings.txt.golden"
        ( renderFixtureForGolden
            "test/fixtures/income-and-warnings.journal"
            defaultOptions {Lib.includeIncome = True}
            [Lib.EriRecord "IE00B3XXRP09" (fromGregorian 2024 6 30) "USD" (325 / 10000)]
        )
    ]
