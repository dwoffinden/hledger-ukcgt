{-# LANGUAGE TemplateHaskell #-}

-- | Excess Reported Income (ERI) CSV loading and journal FX resolution for UK
-- offshore reporting funds (Offshore Funds (Tax) Regulations 2009, regs 94 & 99).
--
-- Accepts CSV files (or directories of @*.csv@ files) in @cgt-calc@'s 4-column format:
-- @ISIN,Fund Reporting Period End Date,Currency,Excess of reporting income over distribution@
module Hledger.Ukcgt.Eri
  ( EriRecord (..),
    ResolvedEri (..),
    defaultEriDir,
    resolveEriFiles,
    eriDistributionDate,
    parseEriCsv,
    loadEriFiles,
    resolveEriRecords,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (filterM, forM, when)
import Data.Char (toLower)
import Data.List (elemIndex, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (Day, addGregorianMonthsClip)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Hledger.Data.Types (CommoditySymbol, Quantity)
import Hledger.Data.Valuation (PriceOracle)
import Hledger.Ukcgt.Currency (currencyCodeAliases, targetCurrencyIsoCode)
import Hledger.Ukcgt.Types (CommodityMeta (..), unIsin)
import Language.Haskell.TH (runIO)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, (</>))
import Text.Read (readMaybe)

-- | Compile-time default ERI directory baked in via the @DEFAULT_ERI_DIR@ build-time
-- environment variable (e.g. from @flake.nix@'s data-only @cgt-calc-eri-data@
-- derivation). 'Nothing' on plain Hackage / Cabal builds without @DEFAULT_ERI_DIR@.
defaultEriDir :: Maybe FilePath
defaultEriDir =
  $( do
       mDir <- runIO (lookupEnv "DEFAULT_ERI_DIR")
       case mDir of
         Just p | not (null p) -> [|Just p|]
         _ -> [|Nothing|]
   )

-- | Resolve the effective ordered list of ERI paths from an optional baked-in default
-- directory, @--no-eri@, and explicit @--eri-file@ paths (explicit paths come last so
-- they augment and override entries in the baked-in default).
resolveEriFiles :: Maybe FilePath -> Bool -> [FilePath] -> [FilePath]
resolveEriFiles mDefault disableDefault explicitPaths
  | disableDefault = explicitPaths
  | otherwise = maybeToList mDefault ++ explicitPaths

-- | A raw Excess Reported Income (ERI) entry parsed from a @cgt-calc@-compatible CSV.
data EriRecord = EriRecord
  { -- | Uppercased fund ISIN (e.g. @\"IE00B3X1LS57\"@).
    isin :: Text,
    -- | End date of the fund's accounting / reporting period.
    reportingPeriodEnd :: Day,
    -- | Uppercased ISO 4217 currency code of 'eriPerUnit' (e.g. @\"GBP\"@ or @\"USD\"@).
    currency :: Text,
    -- | Excess of reportable income over distributions per unit in 'currency'.
    eriPerUnit :: Rational
  }
  deriving (Eq, Show)

-- | An ERI entry matched to a specific journal commodity, with its statutory
-- 6-month distribution date and target-currency conversion (or deferred FX error
-- if the rate is unavailable — only raised if units are held on 'reportingPeriodEnd').
data ResolvedEri = ResolvedEri
  { commodity :: CommoditySymbol,
    isin :: Text,
    reportingPeriodEnd :: Day,
    distributionDate :: Day,
    originalCurrency :: Text,
    eriPerUnitOriginal :: Rational,
    eriPerUnitTarget :: Either Text Rational
  }
  deriving (Eq, Show)

-- | Compute the statutory fund distribution date (6 calendar months after the
-- reporting period end date, SI 2009/3001 reg 94(4), matching @cgt-calc@).
eriDistributionDate :: Day -> Day
eriDistributionDate = addGregorianMonthsClip 6

stripBom :: Text -> Text
stripBom txt = fromMaybe txt (T.stripPrefix "\xFEFF" txt)

stripCr :: Text -> Text
stripCr txt = fromMaybe txt (T.stripSuffix "\r" txt)

-- | Parse a single RFC-4180 CSV line into unquoted fields.
parseCsvLine :: Text -> Either String [Text]
parseCsvLine input = go [] (T.unpack input)
  where
    go acc [] = Right (reverse acc)
    go acc s = do
      (field, rest) <- parseField s
      case rest of
        [] -> Right (reverse (T.pack field : acc))
        [','] -> Right (reverse ("" : T.pack field : acc))
        ',' : xs -> go (T.pack field : acc) xs
        c : _ -> Left ("unexpected character '" ++ [c] ++ "' after quoted CSV field")

    parseField ('"' : xs) = parseQuoted [] xs
    parseField xs =
      let (fld, rest) = break (== ',') xs
       in Right (fld, rest)

    parseQuoted acc ('"' : '"' : xs) = parseQuoted ('"' : acc) xs
    parseQuoted acc ('"' : xs) = Right (reverse acc, xs)
    parseQuoted acc (c : xs) = parseQuoted (c : acc) xs
    parseQuoted _ [] = Left "unterminated quoted CSV field"

parseEriDate :: Text -> Maybe Day
parseEriDate raw =
  let s = T.unpack (T.strip raw)
   in parseTimeM True defaultTimeLocale "%d/%m/%Y" s
        <|> parseTimeM True defaultTimeLocale "%Y-%m-%d" s

parseEriAmount :: Text -> Maybe Rational
parseEriAmount raw = do
  let cleaned = T.unpack (T.strip raw)
  q <- readMaybe cleaned :: Maybe Quantity
  if q < 0 then Nothing else Just (toRational q)

-- | Parse a @cgt-calc@-format ERI CSV document into validated 'EriRecord's.
parseEriCsv :: FilePath -> Text -> Either String [EriRecord]
parseEriCsv sourceName rawContent = do
  let numberedLines =
        [ (lineNo, stripCr line)
        | (lineNo, line) <- zip [1 :: Int ..] (T.lines (stripBom rawContent)),
          not (T.null (T.strip (stripCr line)))
        ]
  case numberedLines of
    [] -> Left (sourceName ++ ": ERI CSV file is empty")
    (hdrLineNo, hdrLine) : dataLines -> do
      hdrFields <- mapErr hdrLineNo (parseCsvLine hdrLine)
      let normHdr = map (T.toLower . T.strip) hdrFields
          findCol colName =
            case elemIndex (T.toLower colName) normHdr of
              Just idx -> Right idx
              Nothing ->
                Left $
                  sourceName
                    ++ ":"
                    ++ show hdrLineNo
                    ++ ": missing required ERI CSV column '"
                    ++ T.unpack colName
                    ++ "'"
      idxIsin <- findCol "ISIN"
      idxDate <- findCol "Fund Reporting Period End Date"
      idxCurr <- findCol "Currency"
      idxAmt <- findCol "Excess of reporting income over distribution"
      let maxIdx = maximum [idxIsin, idxDate, idxCurr, idxAmt]
      forM dataLines $ \(lineNo, line) -> do
        fields <- mapErr lineNo (parseCsvLine line)
        if length fields <= maxIdx
          then
            Left $
              sourceName
                ++ ":"
                ++ show lineNo
                ++ ": expected at least "
                ++ show (maxIdx + 1)
                ++ " CSV columns, got "
                ++ show (length fields)
          else do
            let rawIsin = T.toUpper (T.strip (fields !! idxIsin))
                rawDate = fields !! idxDate
                rawCurr = T.toUpper (T.strip (fields !! idxCurr))
                rawAmt = fields !! idxAmt
            when (T.null rawIsin) $
              Left (sourceName ++ ":" ++ show lineNo ++ ": empty ISIN")
            when (T.null rawCurr) $
              Left (sourceName ++ ":" ++ show lineNo ++ ": empty currency")
            d <-
              maybe
                ( Left $
                    sourceName
                      ++ ":"
                      ++ show lineNo
                      ++ ": invalid ERI date '"
                      ++ T.unpack rawDate
                      ++ "' (expected DD/MM/YYYY or YYYY-MM-DD)"
                )
                Right
                (parseEriDate rawDate)
            amt <-
              maybe
                ( Left $
                    sourceName
                      ++ ":"
                      ++ show lineNo
                      ++ ": invalid ERI amount '"
                      ++ T.unpack rawAmt
                      ++ "'"
                )
                Right
                (parseEriAmount rawAmt)
            Right
              EriRecord
                { isin = rawIsin,
                  reportingPeriodEnd = d,
                  currency = rawCurr,
                  eriPerUnit = amt
                }
  where
    mapErr :: Int -> Either String a -> Either String a
    mapErr lineNo = either (\msg -> Left (sourceName ++ ":" ++ show lineNo ++ ": " ++ msg)) Right

expandEriPath :: FilePath -> IO (Either String [FilePath])
expandEriPath path = do
  isDir <- doesDirectoryExist path
  if isDir
    then do
      entries <- sort <$> listDirectory path
      let csvCandidates =
            [ path </> name
            | name <- entries,
              map toLower (takeExtension name) == ".csv"
            ]
      files <- filterM doesFileExist csvCandidates
      pure (Right files)
    else do
      isFile <- doesFileExist path
      if isFile
        then pure (Right [path])
        else pure (Left ("ERI file or directory does not exist: " ++ path))

-- | Load and deduplicate 'EriRecord's from one or more CSV files or directories of @*.csv@ files.
-- When the same @(ISIN, reportingPeriodEnd)@ appears multiple times, later files override earlier ones.
loadEriFiles :: [FilePath] -> IO (Either String [EriRecord])
loadEriFiles [] = pure (Right [])
loadEriFiles paths = do
  expanded <- traverse expandEriPath paths
  case sequence expanded of
    Left err -> pure (Left err)
    Right fileLists -> do
      let allFiles = concat fileLists
      parsed <- forM allFiles $ \fp -> do
        content <- TIO.readFile fp
        pure (parseEriCsv fp content)
      pure $ do
        recordLists <- sequence parsed
        let deduped =
              Map.fromList
                [ ((r.isin, r.reportingPeriodEnd), r)
                | r <- concat recordLists
                ]
        Right (Map.elems deduped)

-- | Convert an ERI per-unit figure from @origCurr@ into @targetCurr@ on @distDate@
-- using the journal's @P@ price oracle.
convertEriPerUnit ::
  PriceOracle ->
  Day ->
  Text ->
  Text ->
  Rational ->
  Either Text Rational
convertEriPerUnit oracle distDate origCurr targetCurr amt
  | origUpper == targetIso = Right amt
  | otherwise =
      case lookupRate of
        Just rate -> Right (amt * toRational rate)
        Nothing ->
          Left $
            "missing P exchange rate directive for "
              <> origUpper
              <> " -> "
              <> targetCurr
              <> " on or before "
              <> T.pack (show distDate)
  where
    origUpper = T.toUpper (T.strip origCurr)
    targetIso = targetCurrencyIsoCode targetCurr
    fromAliases = currencyCodeAliases origUpper
    toAliases = currencyCodeAliases targetIso
    lookupRate =
      listToMaybe
        [ rate
        | fromSym <- fromAliases,
          toSym <- targetCurr : toAliases,
          Just (_, rate) <- [oracle (distDate, fromSym, Just toSym)],
          rate > 0
        ]

-- | Link parsed 'EriRecord's to commodities declaring matching @; isin:@ tags,
-- compute each entry's 6-month distribution date, and prepare target-currency conversions.
resolveEriRecords ::
  PriceOracle ->
  Text ->
  Map CommoditySymbol CommodityMeta ->
  [CommoditySymbol] ->
  [EriRecord] ->
  [ResolvedEri]
resolveEriRecords oracle targetCurr metaMap comms records
  | null records = []
  | otherwise =
      [ ResolvedEri
          { commodity = comm,
            isin = isinCode,
            reportingPeriodEnd = rec.reportingPeriodEnd,
            distributionDate = distDate,
            originalCurrency = rec.currency,
            eriPerUnitOriginal = rec.eriPerUnit,
            eriPerUnitTarget =
              convertEriPerUnit oracle distDate rec.currency targetCurr rec.eriPerUnit
          }
      | comm <- comms,
        Just isinVal <- [Map.lookup comm metaMap >>= (.isin)],
        let isinCode = unIsin isinVal,
        rec <- Map.findWithDefault [] isinCode recordsByIsin,
        let distDate = eriDistributionDate rec.reportingPeriodEnd
      ]
  where
    recordsByIsin =
      Map.fromListWith
        (++)
        [(r.isin, [r]) | r <- records]
