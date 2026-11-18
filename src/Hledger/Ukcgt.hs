-- | Top-level entry point and public facade for @hledger-ukcgt@.
module Hledger.Ukcgt
  ( -- * Entry Points
    main,
    runApp,

    -- * Journal Extraction
    extractJournalPortfolioWithPrices,
    extractJournalPortfolio,
    extractJournalRows,
    readJournalPortfolioWithPrices,
    readJournalPortfolio,
    readJournalRows,
    resolveCommodities,
    processTxn,

    -- * CLI & Query Configuration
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
    CgtRow (..),
    TradeRow (..),
    RestructuringRow (..),
    SpinOffRow (..),
    TradeType (..),
  )
where

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import Hledger.Ukcgt.Calc.Types (formatCalcError)
import Hledger.Ukcgt.Cli
  ( Options (..),
    cliParserInfo,
    defaultAccountQuery,
    defaultAccountQueryText,
    defaultFeesRegex,
    defaultOptions,
    defaultStampDutyRegex,
    parseAccountQuery,
    resolveJournalPath,
    validateExecOptions,
  )
import Hledger.Ukcgt.Currency (isCurrencyCommodity)
import Hledger.Ukcgt.Export
  ( OutputFormat (..),
    approximateSpinOffs,
    execExternalCalculator,
    rebaseSplits,
    rowToLine,
    rowToLineWithCurrency,
  )
import Hledger.Ukcgt.Extract
  ( extractJournalPortfolio,
    extractJournalPortfolioWithPrices,
    extractJournalRows,
    processTxn,
    readJournalPortfolio,
    readJournalPortfolioWithPrices,
    readJournalRows,
    resolveCommodities,
  )
import Hledger.Ukcgt.Report.Text (renderPortfolioTextReportWithPrices)
import Hledger.Ukcgt.Types
  ( CgtRow (..),
    RestructuringRow (..),
    SpinOffRow (..),
    TradeRow (..),
    TradeType (..),
    cgtRowCommodity,
  )
import Options.Applicative (execParser)
import System.Exit (die)
import System.IO (stderr)

-- | CLI entry point parsing command-line flags and printing output to @stdout@.
main :: IO ()
main = execParser cliParserInfo >>= runApp TIO.putStrLn

-- | Execute @hledger-ukcgt@ with the given line-output callback and 'Options'.
runApp :: (Text -> IO ()) -> Options -> IO ()
runApp outputFn opts = do
  either die pure (validateExecOptions opts)
  journalPath <- resolveJournalPath opts.journalFile >>= either die pure
  (resolvedComms, chronologicalRows, valuations) <-
    readJournalPortfolioWithPrices journalPath opts >>= either die pure
  let resolvedSet = Set.fromList resolvedComms
      keepResolved row = null resolvedComms || Set.member (cgtRowCommodity row) resolvedSet
      formatRow = rowToLineWithCurrency opts.targetCurrency opts.outputFormat
  outputRows <- case opts.outputFormat of
    OutputText ->
      either
        die
        pure
        (renderPortfolioTextReportWithPrices resolvedComms opts.targetCurrency valuations chronologicalRows)
    OutputWebCgtCalculator -> do
      (warns, approxRows) <- either (die . formatCalcError) pure (approximateSpinOffs chronologicalRows)
      mapM_ (TIO.hPutStrLn stderr) warns
      let visibleRows = filter keepResolved (rebaseSplits approxRows)
      pure $ concatMap formatRow visibleRows
    OutputGallowayCgtCalc -> do
      (warns, approxRows) <- either (die . formatCalcError) pure (approximateSpinOffs chronologicalRows)
      mapM_ (TIO.hPutStrLn stderr) warns
      let visibleRows = filter keepResolved approxRows
      pure $ concatMap formatRow visibleRows
    OutputKapjiCgtCalc ->
      -- Deliberately retain all spin-off ancestor/sibling rows in chronologicalRows:
      -- cgt-calc computes spin-off cost basis natively across the full raw transaction
      -- stream and requires the parent security's acquisition history to be present.
      pure $
        "Date,Action,Symbol,Quantity,Price,Fees,Currency"
          : concatMap formatRow chronologicalRows
    OutputDebug ->
      pure $ concatMap formatRow (filter keepResolved chronologicalRows)
  if opts.execExternal
    then execExternalCalculator opts.outputFormat outputRows chronologicalRows opts.execArgs
    else mapM_ outputFn outputRows
