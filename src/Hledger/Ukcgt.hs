-- | Top-level entry point and facade for @hledger-ukcgt@.
--
-- __Stability__: @hledger-ukcgt@ is primarily a command-line application; its
-- @Hledger.Ukcgt.*@ modules are exposed for testing and inspection, and only
-- the CLI interface is covered by the package's PVP versioning contract.
module Hledger.Ukcgt
  ( -- * Entry Points
    main,
    runApp,

    -- * Journal Extraction
    ExtractedPortfolio (..),
    extractCommodityMeta,
    extractJournalPortfolioWithEri,
    extractJournalPortfolioData,
    extractJournalPortfolioWithPrices,
    extractJournalPortfolio,
    extractJournalRows,
    readJournalPortfolioData,
    readJournalPortfolioWithPrices,
    readJournalPortfolio,
    readJournalRows,
    resolveCommodities,
    processTxn,

    -- * Excess Reported Income (ERI)
    EriRecord (..),
    ResolvedEri (..),
    defaultEriDir,
    resolveEriFiles,
    eriDistributionDate,
    parseEriCsv,
    loadEriFiles,
    resolveEriRecords,

    -- * CLI & Query Configuration
    ColorMode (..),
    resolveUseColor,
    Options (..),
    defaultOptions,
    defaultAccountQuery,
    defaultAccountQueryText,
    parseAccountQuery,
    defaultFeesRegex,
    defaultStampDutyRegex,

    -- * Currency & Export Helpers
    isCurrencyCommodity,
    OutputFormat (..),
    rebaseSplits,
    rowToLine,
    rowToLineWithCurrency,

    -- * Core Row Types
    CommodityMeta (..),
    CgtRow (..),
    TradeRow (..),
    RestructuringRow (..),
    SpinOffRow (..),
    TradeType (..),
  )
where

import Control.Monad (when)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import Hledger.Ukcgt.Calc.Types (formatCalcError)
import Hledger.Ukcgt.Cli
  ( ColorMode (..),
    Options (..),
    cliParserInfo,
    defaultAccountQuery,
    defaultAccountQueryText,
    defaultFeesRegex,
    defaultOptions,
    defaultStampDutyRegex,
    parseAccountQuery,
    resolveJournalPath,
    resolveUseColor,
    validateExecOptions,
  )
import Hledger.Ukcgt.Currency (isCurrencyCommodity)
import Hledger.Ukcgt.Eri
  ( EriRecord (..),
    ResolvedEri (..),
    defaultEriDir,
    eriDistributionDate,
    loadEriFiles,
    parseEriCsv,
    resolveEriFiles,
    resolveEriRecords,
  )
import Hledger.Ukcgt.Export
  ( OutputFormat (..),
    approximateSpinOffs,
    execExternalCalculator,
    formatKapjiCgtCalcLines,
    rebaseSplits,
    rowToLine,
    rowToLineWithCurrency,
  )
import Hledger.Ukcgt.Extract
  ( ExtractedPortfolio (..),
    extractCommodityMeta,
    extractJournalPortfolio,
    extractJournalPortfolioData,
    extractJournalPortfolioWithEri,
    extractJournalPortfolioWithPrices,
    extractJournalRows,
    processTxn,
    readJournalPortfolio,
    readJournalPortfolioData,
    readJournalPortfolioWithPrices,
    readJournalRows,
    resolveCommodities,
  )
import Hledger.Ukcgt.Report.Text (renderPortfolioTextReportStyled)
import Hledger.Ukcgt.Types
  ( CgtRow (..),
    CommodityMeta (..),
    JournalWarning,
    RestructuringRow (..),
    SpinOffRow (..),
    TradeRow (..),
    TradeType (..),
    cgtRowCommodity,
    formatJournalWarning,
  )
import Options.Applicative (execParser)
import System.Exit (die)
import System.IO (stderr, stdout)

-- | CLI entry point parsing command-line flags and printing output to @stdout@.
main :: IO ()
main = execParser cliParserInfo >>= runApp TIO.putStrLn

-- | Execute @hledger-ukcgt@ with the given line-output callback and 'Options'.
runApp :: (Text -> IO ()) -> Options -> IO ()
runApp outputFn opts = do
  either die pure (validateExecOptions opts)
  journalPath <- resolveJournalPath opts.journalFile >>= either die pure
  extracted <- readJournalPortfolioData journalPath opts >>= either die pure
  let resolvedComms = extracted.resolvedCommodities
      chronologicalRows = extracted.rows
      valuations = extracted.valuations
      commodityMeta = extracted.commodityMeta
      resolvedEris = extracted.resolvedEris
      incomeEntries = extracted.incomeEntries
      journalWarnings = extracted.warnings
      emitStderrWarnings :: [JournalWarning] -> IO ()
      emitStderrWarnings = mapM_ (\w -> TIO.hPutStrLn stderr ("Warning: " <> formatJournalWarning w))
      resolvedSet = Set.fromList resolvedComms
      keepResolved row = null resolvedComms || Set.member (cgtRowCommodity row) resolvedSet
      formatRow = rowToLineWithCurrency opts.targetCurrency opts.outputFormat
  outputRows <- case opts.outputFormat of
    OutputText -> do
      useColor <- resolveUseColor stdout opts.colorMode
      either
        die
        pure
        ( renderPortfolioTextReportStyled
            useColor
            resolvedComms
            opts.targetCurrency
            valuations
            resolvedEris
            opts.includeIncome
            incomeEntries
            journalWarnings
            chronologicalRows
        )
    OutputWebCgtCalculator -> do
      emitStderrWarnings journalWarnings
      (warns, approxRows) <- either (die . formatCalcError) pure (approximateSpinOffs chronologicalRows)
      mapM_ (TIO.hPutStrLn stderr) warns
      let visibleRows = filter keepResolved (rebaseSplits approxRows)
      pure $ concatMap formatRow visibleRows
    OutputGallowayCgtCalc -> do
      emitStderrWarnings journalWarnings
      (warns, approxRows) <- either (die . formatCalcError) pure (approximateSpinOffs chronologicalRows)
      mapM_ (TIO.hPutStrLn stderr) warns
      let visibleRows = filter keepResolved approxRows
      pure $ concatMap formatRow visibleRows
    OutputKapjiCgtCalc -> do
      emitStderrWarnings journalWarnings
      -- Deliberately retain all spin-off ancestor/sibling rows in chronologicalRows:
      -- cgt-calc computes spin-off cost basis natively across the full raw transaction
      -- stream and requires the parent security's acquisition history to be present.
      pure $ formatKapjiCgtCalcLines opts.targetCurrency commodityMeta chronologicalRows
    OutputDebug -> do
      emitStderrWarnings journalWarnings
      pure $ concatMap formatRow (filter keepResolved chronologicalRows)
  if opts.execExternal
    then execExternalCalculator opts.outputFormat outputRows chronologicalRows commodityMeta opts.execArgs
    else mapM_ outputFn outputRows
  when (opts.strictMode && not (null journalWarnings)) $
    die $
      "Strict mode failed with " ++ show (length journalWarnings) ++ " warning(s)."
