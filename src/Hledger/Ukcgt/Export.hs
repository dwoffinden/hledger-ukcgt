{-# LANGUAGE CPP #-}

-- | Formatting and pre-rebasing transforms for external UK CGT calculators
-- (@cgt-calc@, @cgtcalc@, @LateGenXer/finance@, and @cgtcalculator.com@).
module Hledger.Ukcgt.Export
  ( OutputFormat (..),
    KapjiExecFiles (..),
    rebaseSplits,
    approximateSpinOffs,
    rowToLine,
    rowToLineWithCurrency,
    formatKapjiCgtCalcLines,
    formatKapjiSpinOffsCsv,
    formatKapjiSpinOffPricesCsv,
    formatKapjiIsinTranslationCsv,
    withPricesInput,
    buildKapjiExecArgs,
    execExternalCalculator,
  )
where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, rtsSupportsBoundThreads, takeMVar)
import Control.Exception (catchJust, finally)
import Data.Containers.ListUtils (nubOrd)
import Data.Decimal (roundTo)
import qualified Data.Foldable as F
import Data.List (intercalate, isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (Day)
import Data.Time.Format (defaultTimeLocale, formatTime)
import GHC.IO.Exception (IOErrorType (ResourceVanished), ioe_type)
import Hledger.Data.Types (CommoditySymbol)
import Hledger.Ukcgt.Calc (calculatePortfolioCgt)
import Hledger.Ukcgt.Calc.Types
  ( CalcError,
    CorporateAction (..),
    PortfolioCgtReport (..),
    SpinOffDetails (..),
    quantityToRational,
  )
import Hledger.Ukcgt.Currency (targetCurrencyIsoCode)
import Hledger.Ukcgt.Printf ()
import Hledger.Ukcgt.Types
  ( CgtRow (..),
    CommodityMeta (..),
    Market (..),
    RestructuringRow (..),
    SpinOffRow (..),
    TradeRow (..),
    TradeType (..),
    cgtRowCommodity,
    isSpinOffRow,
    restructuringFactor,
    rowInvolvedCommodities,
    unIsin,
  )
import System.Directory (findExecutable)
import System.Exit (ExitCode (..), die, exitWith)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (WriteMode), hClose, hFlush, hSetEncoding, utf8, withFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), StdStream (CreatePipe), proc, waitForProcess, withCreateProcess)
import Text.Printf (printf)
#ifdef USE_FIFO
import Control.Concurrent (MVar, readMVar, tryPutMVar)
import Control.Exception (bracket, tryJust)
import GHC.IO.Exception (IOErrorType (NoSuchThing))
import System.IO.Error (catchIOError)
import System.Posix.Files (createNamedPipe, ownerReadMode, ownerWriteMode, removeLink, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), defaultFileFlags, fdToHandle, openFd)
import System.Timeout (timeout)
#endif

-- | Output format selected via @-o@ / @--output@.
--
-- Note on naming: two distinct third-party UK CGT CLI tools are named @cgt-calc@
-- and @cgtcalc@ (differing only by a hyphen on the command line, which disappears
-- in PascalCase). Internally we retain their original author names ('OutputKapjiCgtCalc'
-- vs 'OutputGallowayCgtCalc') so the two formats cannot be confused in code.
data OutputFormat
  = -- | @--output text@ (default): Native UK CGT plain-text calculation report.
    OutputText
  | -- | @--output cgtcalculator.com@: Tab-separated trade format for <https://cgtcalculator.com>.
    OutputWebCgtCalculator
  | -- | @--output cgt-calc@: CSV @--raw-file@ format for @cgt-calc@
    -- (<https://github.com/cgt-calc/capital-gains-calculator>, originally created by @KapJI@).
    OutputKapjiCgtCalc
  | -- | @--output cgtcalc@: Space-separated format for @cgtcalc@
    -- (<https://github.com/mattjgalloway/cgtcalc>, created by Matt Galloway) and
    -- <https://github.com/LateGenXer/finance>.
    OutputGallowayCgtCalc
  | -- | @--output debug@: Dumps the internal 'Show' representation of extracted 'CgtRow's.
    OutputDebug
  deriving (Show, Eq)

formatTradeDirection :: TradeType -> String
formatTradeDirection Buy = "BUY"
formatTradeDirection Sell = "SELL"

formatIsoDate :: Day -> String
formatIsoDate = formatTime defaultTimeLocale "%Y-%m-%d"

formatUkDate :: Day -> String
formatUkDate = formatTime defaultTimeLocale "%d/%m/%Y"

-- | Pre-rebase all 'Trade' and 'SpinOff' quantities and unit prices into
-- post-restructuring units, removing 'Restructuring' rows.
--
-- Required for 'OutputWebCgtCalculator' because @cgtcalculator.com@ truncates @R@-rebased
-- share counts to whole integers (destroying fractional pre-split shares) and allows
-- at most one @R@ row per stock.
rebaseSplits :: [CgtRow] -> [CgtRow]
rebaseSplits = snd . foldr step (Map.empty, [])
  where
    step :: CgtRow -> (Map CommoditySymbol Rational, [CgtRow]) -> (Map CommoditySymbol Rational, [CgtRow])
    step (Restructuring rr) (factors, acc)
      | rr.oldQty > 0 && rr.newQty > 0 =
          let factor = toRational rr.newQty / toRational rr.oldQty
              prev = Map.findWithDefault 1 rr.commodity factors
           in (Map.insert rr.commodity (prev * factor) factors, acc)
      | otherwise = (factors, acc)
    step row@(Trade tr) (factors, acc) =
      let cumFactor = Map.findWithDefault 1 tr.commodity factors
       in if cumFactor == 1
            then (factors, row : acc)
            else
              let qtyRat = toRational tr.qty * cumFactor
                  balRat = toRational tr.balance * cumFactor
                  grossRat = toRational tr.grossAmount
                  priceRat = if qtyRat /= 0 then grossRat / qtyRat else 0
                  rebasedRow =
                    Trade
                      TradeRow
                        { date = tr.date,
                          tradeType = tr.tradeType,
                          commodity = tr.commodity,
                          qty = roundTo 8 (fromRational qtyRat),
                          price = roundTo 8 (fromRational priceRat),
                          grossAmount = tr.grossAmount,
                          expenses = tr.expenses,
                          tax = tr.tax,
                          balance = roundTo 8 (fromRational balRat),
                          notes = tr.notes
                        }
               in (factors, rebasedRow : acc)
    step row@(SpinOff sr) (factors, acc) =
      let cumFactor = Map.findWithDefault 1 sr.commodity factors
       in if cumFactor == 1
            then (factors, row : acc)
            else
              let qtyRat = toRational sr.qty * cumFactor
                  balRat = toRational sr.balance * cumFactor
                  priceRat = toRational sr.childPrice / cumFactor
                  rebasedRow =
                    SpinOff
                      SpinOffRow
                        { date = sr.date,
                          commodity = sr.commodity,
                          parentCommodity = sr.parentCommodity,
                          qty = roundTo 8 (fromRational qtyRat),
                          balance = roundTo 8 (fromRational balRat),
                          childPrice = roundTo 8 (fromRational priceRat),
                          parentPrice = sr.parentPrice,
                          expenses = sr.expenses,
                          notes = sr.notes
                        }
               in (factors, rebasedRow : acc)

-- | Convert a 'SpinOff' row into a synthetic 'Buy' 'Trade' row at its apportioned UK CGT cost basis.
spinOffToBuyRow :: Map (Day, Text, Text) Rational -> CgtRow -> CgtRow
spinOffToBuyRow childCostMap (SpinOff sr) =
  let appCost = Map.findWithDefault 0 (sr.date, sr.commodity, sr.parentCommodity) childCostMap
      qtyRat = quantityToRational sr.qty
      unitPriceRat = if qtyRat > 0 then appCost / qtyRat else 0
   in Trade
        TradeRow
          { date = sr.date,
            tradeType = Buy,
            commodity = sr.commodity,
            qty = sr.qty,
            price = roundTo 8 (fromRational unitPriceRat),
            grossAmount = roundTo 8 (fromRational appCost),
            expenses = sr.expenses,
            tax = 0,
            balance = sr.balance,
            notes = sr.notes
          }
spinOffToBuyRow _ row = row

-- | Scale historical parent 'Buy' costs by @retainRatio@ when no pre-spin-off parent 'Sell'
-- prevents exact pre-rebasing, or record an explanatory note/warning otherwise.
scaleParentHistory ::
  ([Text], [CgtRow]) ->
  ((Day, Text), Rational) ->
  ([Text], [CgtRow])
scaleParentHistory (warns, curRows) ((dSpin, pComm), retainRatio)
  | not hasSellBefore = (warns, map scaleRow curRows)
  | not hasSellAfter =
      let note =
            "Note: parent "
              <> pComm
              <> " had disposals before the "
              <> T.pack (show dSpin)
              <> " spin-off; leaving historical "
              <> pComm
              <> " buy costs unscaled (no post-spin-off disposals of "
              <> pComm
              <> " affected)."
       in (warns ++ [note], curRows)
  | otherwise =
      let warning =
            "Warning: parent "
              <> pComm
              <> " has disposals both before and after the "
              <> T.pack (show dSpin)
              <> " spin-off; external format lacks a cost-reduction action, so post-spin-off "
              <> pComm
              <> " disposals will overstate allowable cost (use -o text or -o cgt-calc for exact figures)."
       in (warns ++ [warning], curRows)
  where
    hasSellBefore =
      not $
        null
          [ ()
          | Trade tr <- curRows,
            tr.commodity == pComm,
            tr.tradeType == Sell,
            tr.date <= dSpin
          ]
    hasSellAfter =
      not $
        null
          [ ()
          | Trade tr <- curRows,
            tr.commodity == pComm,
            tr.tradeType == Sell,
            tr.date > dSpin
          ]
    scaleRow (Trade tr)
      | tr.commodity == pComm && tr.tradeType == Buy && tr.date <= dSpin =
          let gross' = quantityToRational tr.grossAmount * retainRatio
              qtyRat = quantityToRational tr.qty
              price' = if qtyRat /= 0 then gross' / qtyRat else 0
              exp' = quantityToRational tr.expenses * retainRatio
              tax' = quantityToRational tr.tax * retainRatio
           in Trade
                TradeRow
                  { date = tr.date,
                    tradeType = tr.tradeType,
                    commodity = tr.commodity,
                    qty = tr.qty,
                    price = roundTo 8 (fromRational price'),
                    grossAmount = roundTo 8 (fromRational gross'),
                    expenses = roundTo 8 (fromRational exp'),
                    tax = roundTo 8 (fromRational tax'),
                    balance = tr.balance,
                    notes = tr.notes
                  }
    scaleRow r = r

-- | Convert 'SpinOff' rows into synthetic 'Buy' 'Trade' rows at their apportioned UK CGT cost basis
-- and scale pre-spin-off parent 'Buy' rows when no intervening parent 'Sell' prevents exact
-- pre-rebasing (used for external calculators like @cgtcalc@ and @cgtcalculator.com@ that have
-- no native spin-off action).
--
-- Returns @(warnings, convertedRows)@.
approximateSpinOffs :: [CgtRow] -> Either CalcError ([Text], [CgtRow])
approximateSpinOffs rows
  | not (any isSpinOffRow rows) = Right ([], rows)
  | otherwise = do
      report <- calculatePortfolioCgt [] rows
      let childCostMap =
            Map.fromList
              [ ((s.date, s.commodity, s.parentCommodity), s.apportionedCost)
              | SpinOffAction s <- report.corporateActions
              ]
          -- Unique parent spin-off retention ratios (deduplicated per (date, parent) so
          -- simultaneous multi-child spin-offs scale the parent once by newCost/oldCost).
          parentEvents =
            Map.toAscList $
              Map.fromList
                [ ( (s.date, s.parentCommodity),
                    if s.parentOldCost > 0 then s.parentNewCost / s.parentOldCost else 1
                  )
                | SpinOffAction s <- report.corporateActions
                ]
          baseRows = map (spinOffToBuyRow childCostMap) rows
      Right (F.foldl' scaleParentHistory ([], baseRows) parentEvents)

formatWebCgtCalculatorRow :: CgtRow -> [Text]
formatWebCgtCalculatorRow (Trade tr) =
  [ T.pack $
      printf
        (intercalate "\t" ["%s", "%s", "%s", "%f", "%.8f", "%.4f", "%.4f"])
        (formatTradeDirection tr.tradeType)
        (formatUkDate tr.date)
        (T.unpack tr.commodity)
        tr.qty
        tr.price
        tr.expenses
        tr.tax
  ]
formatWebCgtCalculatorRow (Restructuring _) = []
formatWebCgtCalculatorRow (SpinOff _) = []

formatKapjiCgtCalcRow :: Text -> CgtRow -> [Text]
formatKapjiCgtCalcRow isoCurr (Trade tr) =
  let currStr = T.unpack isoCurr
      dateStr = formatIsoDate tr.date
      -- Pre-round price (8 dp) and fees (4 dp) to match the exact decimal precisions formatted
      -- on the BUY/SELL line below (quantity is printed at full Decimal precision via %f).
      -- cgt-calc computes the broker cash balance change from those formatted CSV fields and
      -- errors if a BUY leaves a negative balance (even by sub-penny amounts like -8.0E-10).
      -- %f via PrintfArg Quantity prints the exact Decimal product without floating-point loss.
      roundedPrice = roundTo 8 tr.price
      roundedFees = roundTo 4 (tr.expenses + tr.tax)
      cashAmount = case tr.tradeType of
        Buy -> (tr.qty * roundedPrice) + roundedFees
        Sell -> -((tr.qty * roundedPrice) - roundedFees)
      cashRow =
        T.pack $
          printf "%s,TRANSFER,,1,%f,0.00,%s" dateStr cashAmount currStr
      tradeRow =
        T.pack $
          printf
            "%s,%s,%s,%f,%.8f,%.4f,%s"
            dateStr
            (formatTradeDirection tr.tradeType)
            (T.unpack tr.commodity)
            tr.qty
            tr.price
            (tr.expenses + tr.tax)
            currStr
   in case tr.tradeType of
        Buy -> [cashRow, tradeRow]
        Sell -> [tradeRow, cashRow]
formatKapjiCgtCalcRow isoCurr (Restructuring rr) =
  [ T.pack $
      printf
        "%s,STOCK_SPLIT,%s,%.6f,0.00,0.00,%s"
        (formatIsoDate rr.date)
        (T.unpack rr.commodity)
        (rr.newQty - rr.oldQty)
        (T.unpack isoCurr)
  ]
formatKapjiCgtCalcRow isoCurr (SpinOff sr) =
  let currStr = T.unpack isoCurr
      dateStr = formatIsoDate sr.date
      roundedFees = roundTo 4 sr.expenses
      spinLine =
        T.pack $
          printf
            "%s,SPIN_OFF,%s,%f,,%.4f,%s"
            dateStr
            (T.unpack sr.commodity)
            sr.qty
            sr.expenses
            currStr
   in if roundedFees > 0
        then
          [ T.pack $ printf "%s,TRANSFER,,1,%f,0.00,%s" dateStr roundedFees currStr,
            spinLine
          ]
        else [spinLine]

formatGallowayCgtCalcRow :: CgtRow -> [Text]
formatGallowayCgtCalcRow (Trade tr) =
  [ T.pack $
      printf
        "%s %s %s %f %.8f %.4f"
        (formatTradeDirection tr.tradeType)
        (formatUkDate tr.date)
        (T.unpack tr.commodity)
        tr.qty
        tr.price
        (tr.expenses + tr.tax)
  ]
formatGallowayCgtCalcRow (Restructuring rr) =
  let factor = restructuringFactor rr
   in if factor > 1
        then
          [ T.pack $
              printf "SPLIT %s %s %.6f" (formatUkDate rr.date) (T.unpack rr.commodity) factor
          ]
        else
          [ T.pack $
              printf "UNSPLIT %s %s %.6f" (formatUkDate rr.date) (T.unpack rr.commodity) (1 / factor)
          ]
formatGallowayCgtCalcRow (SpinOff _) = []

-- | Format a 'CgtRow' into line(s) for an external calculator using the given target currency.
rowToLineWithCurrency :: Text -> OutputFormat -> CgtRow -> [Text]
rowToLineWithCurrency _ OutputText _ = []
rowToLineWithCurrency _ OutputWebCgtCalculator row = formatWebCgtCalculatorRow row
rowToLineWithCurrency targetCurr OutputKapjiCgtCalc row =
  formatKapjiCgtCalcRow (targetCurrencyIsoCode targetCurr) row
rowToLineWithCurrency _ OutputGallowayCgtCalc row = formatGallowayCgtCalcRow row
rowToLineWithCurrency _ OutputDebug row = [T.pack (show row)]

-- | Format a 'CgtRow' into line(s) for an external calculator (defaulting CSV currency codes to @GBP@).
rowToLine :: OutputFormat -> CgtRow -> [Text]
rowToLine = rowToLineWithCurrency "£"

-- | Extract the @cgt-calc@ RAW @Market@ value (@LSE@ or @US@) for a commodity, returning
-- 'Nothing' for all other exchanges or undeclared commodities as required by @cgt-calc@.
kapjiMarketCode :: Map CommoditySymbol CommodityMeta -> CommoditySymbol -> Maybe Text
kapjiMarketCode metaMap sym =
  case Map.lookup sym metaMap >>= (.market) of
    Just MarketLse -> Just "LSE"
    Just MarketUs -> Just "US"
    _ -> Nothing

-- | Format the full @cgt-calc@ RAW CSV (header + rows), appending the optional @Market@
-- column whenever any involved commodity declares @; market: LSE@ or @; market: US@.
formatKapjiCgtCalcLines ::
  Text ->
  Map CommoditySymbol CommodityMeta ->
  [CgtRow] ->
  [Text]
formatKapjiCgtCalcLines targetCurr metaMap rows =
  header : concatMap formatRow rows
  where
    isoCurr = targetCurrencyIsoCode targetCurr
    includeMarket =
      any (any (isJust . kapjiMarketCode metaMap) . rowInvolvedCommodities) rows
    header
      | includeMarket = "Date,Action,Symbol,Quantity,Price,Fees,Currency,Market"
      | otherwise = "Date,Action,Symbol,Quantity,Price,Fees,Currency"
    appendMarket line mkt
      | includeMarket = line <> "," <> mkt
      | otherwise = line
    formatRow row =
      let mkt = fromMaybe "" (kapjiMarketCode metaMap (cgtRowCommodity row))
       in case row of
            Trade tr ->
              case formatKapjiCgtCalcRow isoCurr row of
                [l1, l2] -> case tr.tradeType of
                  Buy -> [appendMarket l1 "", appendMarket l2 mkt]
                  Sell -> [appendMarket l1 mkt, appendMarket l2 ""]
                other -> map (`appendMarket` mkt) other
            Restructuring _ ->
              map (`appendMarket` mkt) (formatKapjiCgtCalcRow isoCurr row)
            SpinOff _ ->
              case formatKapjiCgtCalcRow isoCurr row of
                [cashLine, spinLine] -> [appendMarket cashLine "", appendMarket spinLine mkt]
                other -> map (`appendMarket` mkt) other

csvField :: String -> String
csvField s
  | any (`elem` [',', '"', '\n', '\r']) s =
      "\"" ++ concatMap (\c -> if c == '"' then "\"\"" else [c]) s ++ "\""
  | otherwise = s

-- | Build @cgt-calc@'s @--isin-translation-file@ CSV (@ISIN,symbol@) from declared
-- @commodity@ directive @isin:@ tags for commodities present in @rows@.
--
-- Multiple symbols sharing the same ISIN are grouped onto a single row
-- (@ISIN,SYM1,SYM2@), matching @cgt-calc@'s @IsinTranslationEntry@ parser.
formatKapjiIsinTranslationCsv ::
  Map CommoditySymbol CommodityMeta ->
  [CgtRow] ->
  Maybe [Text]
formatKapjiIsinTranslationCsv metaMap rows
  | Map.null byIsin = Nothing
  | otherwise =
      Just $
        "ISIN,symbol"
          : [ T.pack $
                intercalate
                  ","
                  (csvField (T.unpack isinCode) : map (csvField . T.unpack) (nubOrd (sort syms)))
            | (isinCode, syms) <- Map.toAscList byIsin
            ]
  where
    activeSyms = Set.fromList (concatMap rowInvolvedCommodities rows)
    byIsin =
      Map.fromListWith
        (++)
        [ (unIsin isinVal, [sym])
        | sym <- Set.toAscList activeSyms,
          Just isinVal <- [Map.lookup sym metaMap >>= (.isin)]
        ]

-- | Build @cgt-calc@'s @--spin-offs-file@ CSV (@dst,src@) when any 'SpinOff' rows are present.
formatKapjiSpinOffsCsv :: [CgtRow] -> Maybe [Text]
formatKapjiSpinOffsCsv rows =
  case nubOrd [(sr.commodity, sr.parentCommodity) | SpinOff sr <- rows] of
    [] -> Nothing
    pairs ->
      Just $
        "dst,src"
          : [ T.pack $ intercalate "," [csvField (T.unpack dst), csvField (T.unpack src)]
            | (dst, src) <- pairs
            ]

-- | Build @cgt-calc@'s @--prices-file@ CSV (@date,symbol,price@) from extracted journal market
-- prices for every spin-off date where both child and parent prices are present (@> 0@).
formatKapjiSpinOffPricesCsv :: [CgtRow] -> Maybe [Text]
formatKapjiSpinOffPricesCsv rows
  | Map.null priceMap = Nothing
  | otherwise =
      Just $
        "date,symbol,price"
          : [ T.pack $
                intercalate
                  ","
                  [ csvField (formatTime defaultTimeLocale "%b %d, %Y" d),
                    csvField (T.unpack sym),
                    printf "%f" p
                  ]
            | ((d, sym), p) <- Map.toAscList priceMap
            ]
  where
    unpricedSpinDates =
      Set.fromList
        [ sr.date
        | SpinOff sr <- rows,
          sr.childPrice <= 0 || sr.parentPrice <= 0
        ]
    priceMap =
      Map.fromListWith
        (\_ firstPrice -> firstPrice)
        ( concat
            [ [ ((sr.date, sr.commodity), sr.childPrice),
                ((sr.date, sr.parentCommodity), sr.parentPrice)
              ]
            | SpinOff sr <- rows,
              not (Set.member sr.date unpricedSpinDates)
            ]
        )

hasFlag :: String -> [String] -> Bool
hasFlag flagName =
  any (\arg -> arg == flagName || (flagName ++ "=") `isPrefixOf` arg)

-- | Optional auxiliary input file paths passed to @cgt-calc@ under @-x@ / @--exec@.
data KapjiExecFiles = KapjiExecFiles
  { spinOffsFile :: Maybe FilePath,
    pricesFile :: Maybe FilePath,
    isinTranslationFile :: Maybe FilePath
  }
  deriving (Eq, Show)

-- | Build the command-line argument list for @cgt-calc@, piping @--raw-file -@ on @stdin@
-- and omitting any auto-generated flag that the user explicitly supplied in @extraArgs@.
buildKapjiExecArgs :: KapjiExecFiles -> [String] -> [String]
buildKapjiExecArgs files extraArgs =
  rawArgs ++ spinArgs ++ pricesArgs ++ isinArgs ++ extraArgs
  where
    rawArgs
      | hasFlag "--raw-file" extraArgs = []
      | otherwise = ["--raw-file", "-"]
    spinArgs = case files.spinOffsFile of
      Just p | not (hasFlag "--spin-offs-file" extraArgs) -> ["--spin-offs-file", p]
      _ -> []
    pricesArgs = case files.pricesFile of
      Just p | not (hasFlag "--prices-file" extraArgs) -> ["--prices-file", p]
      _ -> []
    isinArgs = case files.isinTranslationFile of
      Just p | not (hasFlag "--isin-translation-file" extraArgs) -> ["--isin-translation-file", p]
      _ -> []

writeUtf8Lines :: FilePath -> [Text] -> IO ()
writeUtf8Lines path ls =
  withFile path WriteMode $ \h -> do
    hSetEncoding h utf8
    TIO.hPutStr h (T.unlines ls)

#ifdef USE_FIFO
-- | Poll non-blocking @O_WRONLY | O_NONBLOCK@ until a reader attaches to @fifoPath@
-- (avoiding blocking GHC's capability inside @unsafe c_open@) or @abortVar@ is signalled,
-- then stream UTF-8 lines through the pipe.
writeFifoUtf8Lines :: MVar () -> FilePath -> [Text] -> IO ()
writeFifoUtf8Lines abortVar fifoPath ls = go
  where
    tryOpen =
      tryJust
        (\e -> if ioe_type e == NoSuchThing then Just () else Nothing)
        (openFd fifoPath WriteOnly defaultFileFlags {nonBlock = True})
    go = do
      res <- tryOpen
      case res of
        Right fd ->
          bracket
            (fdToHandle fd)
            (ignoreBrokenPipe . hClose)
            ( \h -> do
                hSetEncoding h utf8
                TIO.hPutStr h (T.unlines ls)
                hFlush h
            )
        Left () -> do
          mAborted <- timeout 2000 (readMVar abortVar)
          case mAborted of
            Just () -> pure ()
            Nothing -> go
#endif

ignoreBrokenPipe :: IO () -> IO ()
ignoreBrokenPipe act =
  catchJust
    (\e -> if ioe_type e == ResourceVanished then Just () else Nothing)
    act
    (const (pure ()))

writeAndCloseStdin :: Handle -> [Text] -> IO ()
writeAndCloseStdin hin stdinLines =
  ignoreBrokenPipe
    ( do
        hSetEncoding hin utf8
        TIO.hPutStr hin (T.unlines stdinLines)
        hFlush hin
    )
    `finally` ignoreBrokenPipe (hClose hin)

runExternalCommand :: String -> [String] -> Maybe [Text] -> IO ()
runExternalCommand cmd args mStdinLines = do
  mExe <- findExecutable cmd
  case mExe of
    Nothing -> die $ "'" ++ cmd ++ "' executable not found on PATH."
    Just exePath -> do
      let cp = case mStdinLines of
            Nothing -> proc exePath args
            Just _ -> (proc exePath args) {std_in = CreatePipe}
      code <- withCreateProcess cp $ \mHin _ _ ph ->
        case (mStdinLines, mHin) of
          (Just stdinLines, Just hin)
            | rtsSupportsBoundThreads -> do
                done <- newEmptyMVar
                _ <- forkIO (writeAndCloseStdin hin stdinLines `finally` putMVar done ())
                c <- waitForProcess ph
                takeMVar done
                pure c
            | otherwise -> do
                writeAndCloseStdin hin stdinLines
                waitForProcess ph
          _ -> waitForProcess ph
      case code of
        ExitSuccess -> pure ()
        ExitFailure _ -> exitWith code

-- | Provide @--prices-file@ input inside @tmpDir@: streams over a POSIX named FIFO pipe
-- when built with @+fifo@ on non-Windows platforms (with @-threaded@), or writes a
-- temporary @prices.csv@ file on Windows / @-f-fifo@ / non-threaded runtimes.
withPricesInput :: FilePath -> Maybe [Text] -> (Maybe FilePath -> IO a) -> IO a
withPricesInput _ Nothing action = action Nothing
#ifdef USE_FIFO
withPricesInput tmpDir (Just pricesLines) action
  | rtsSupportsBoundThreads = do
      let fifoPath = tmpDir </> "prices.fifo"
      createNamedPipe fifoPath (unionFileModes ownerReadMode ownerWriteMode)
      abortVar <- newEmptyMVar
      done <- newEmptyMVar
      let cleanupFifo = do
            _ <- tryPutMVar abortVar ()
            takeMVar done
            catchIOError (removeLink fifoPath) (const (pure ()))
      _ <-
        forkIO $
          ignoreBrokenPipe (writeFifoUtf8Lines abortVar fifoPath pricesLines)
            `finally` putMVar done ()
      action (Just fifoPath) `finally` cleanupFifo
#endif
withPricesInput tmpDir (Just pricesLines) action = do
  let pricesPath = tmpDir </> "prices.csv"
  writeUtf8Lines pricesPath pricesLines
  action (Just pricesPath)

withOptionalKapjiFiles ::
  Maybe [Text] ->
  Maybe [Text] ->
  Maybe [Text] ->
  (KapjiExecFiles -> IO a) ->
  IO a
withOptionalKapjiFiles mSpinLines mPricesLines mIsinLines action
  | isNothing mSpinLines && isNothing mPricesLines && isNothing mIsinLines =
      action
        KapjiExecFiles
          { spinOffsFile = Nothing,
            pricesFile = Nothing,
            isinTranslationFile = Nothing
          }
  | otherwise =
      withSystemTempDirectory "hledger-ukcgt" $ \tmpDir -> do
        mSpinPath <-
          traverse
            (\ls -> let p = tmpDir </> "spin_offs.csv" in writeUtf8Lines p ls >> pure p)
            mSpinLines
        mIsinPath <-
          traverse
            (\ls -> let p = tmpDir </> "isin_translation.csv" in writeUtf8Lines p ls >> pure p)
            mIsinLines
        withPricesInput tmpDir mPricesLines $ \mPricesPath ->
          action
            KapjiExecFiles
              { spinOffsFile = mSpinPath,
                pricesFile = mPricesPath,
                isinTranslationFile = mIsinPath
              }

-- | Stream formatted trade rows over @stdin@ (creating temporary @spin_offs.csv@ /
-- @isin_translation.csv@ files and a @prices.fifo@ named pipe only when needed) and
-- execute the selected external calculator (@cgt-calc@ or @cgtcalc@), forwarding @extraArgs@.
execExternalCalculator ::
  OutputFormat ->
  [Text] ->
  [CgtRow] ->
  Map CommoditySymbol CommodityMeta ->
  [String] ->
  IO ()
execExternalCalculator fmt outputRows chronologicalRows commodityMeta extraArgs =
  case fmt of
    OutputKapjiCgtCalc -> do
      let mSpinLines
            | hasFlag "--spin-offs-file" extraArgs = Nothing
            | otherwise = formatKapjiSpinOffsCsv chronologicalRows
          mPricesLines
            | hasFlag "--prices-file" extraArgs = Nothing
            | otherwise = formatKapjiSpinOffPricesCsv chronologicalRows
          mIsinLines
            | hasFlag "--isin-translation-file" extraArgs = Nothing
            | otherwise = formatKapjiIsinTranslationCsv commodityMeta chronologicalRows
          mStdin
            | hasFlag "--raw-file" extraArgs = Nothing
            | otherwise = Just outputRows
      withOptionalKapjiFiles mSpinLines mPricesLines mIsinLines $ \files ->
        runExternalCommand "cgt-calc" (buildKapjiExecArgs files extraArgs) mStdin
    OutputGallowayCgtCalc ->
      runExternalCommand "cgtcalc" ("-" : extraArgs) (Just outputRows)
    _ -> die "--exec (-x) is only supported with -o cgt-calc or -o cgtcalc."
