-- | Command-line option parsing, default account queries/regexes, and journal path resolution.
module Hledger.Ukcgt.Cli
  ( ColorMode (..),
    resolveUseColor,
    Options (..),
    defaultOptions,
    optionsParser,
    cliParserInfo,
    validateExecOptions,
    resolveJournalPath,
    defaultAccountQueryText,
    defaultAccountQuery,
    parseAccountQuery,
    defaultFeesRegex,
    defaultStampDutyRegex,
    defaultSplitsRegex,
    defaultIncomeOrEquityRegex,
    defaultDividendsRegex,
    defaultInterestRegex,
    defaultWithholdingTaxRegex,
  )
where

import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (fromGregorian)
import Data.Version (showVersion)
import Hledger.Query
  ( Query,
    matchesQuery,
    parseQuery,
    queryIsDateOrDate2,
  )
import Hledger.Ukcgt.Eri (defaultEriDir, resolveEriFiles)
import Hledger.Ukcgt.Export (OutputFormat (..))
import Hledger.Utils.Regex (Regexp, reString, toRegexCI, toRegexCI')
import Options.Applicative
  ( Mod,
    Parser,
    ParserInfo,
    ReadM,
    auto,
    eitherReader,
    flag,
    fullDesc,
    help,
    helper,
    info,
    infoOption,
    internal,
    long,
    many,
    metavar,
    option,
    optional,
    short,
    showDefaultWith,
    strArgument,
    strOption,
    switch,
    value,
    (<**>),
    (<|>),
  )
import Paths_hledger_ukcgt (version)
import System.Console.ANSI (hNowSupportsANSI)
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (Handle)

-- | Default @hledger@ query selecting taxable asset accounts while excluding UK tax-exempt wrappers.
defaultAccountQueryText :: Text
defaultAccountQueryText = "acct:^assets not:acct:\\b(ISA|LISA|JISA|SIPP|pension)\\b"

-- | Compiled default 'Query' corresponding to 'defaultAccountQueryText'.
defaultAccountQuery :: Query
defaultAccountQuery =
  either error id $ parseAccountQuery defaultAccountQueryText

-- | Parse an account regex or compound @hledger@ query for @--account@,
-- rejecting date filters and unsupported query options.
parseAccountQuery :: Text -> Either String Query
parseAccountQuery rawText = do
  (q, qopts) <- parseQuery (fromGregorian 2000 1 1) rawText
  check q qopts
  where
    check q qopts
      | not (null qopts) =
          Left "Unsupported query option in --account (e.g. inacct:)."
      | matchesQuery queryIsDateOrDate2 q =
          Left "Date filters (date:/date2:) are not supported in --account because UK CGT requires full transaction history to compute Section 104 pools."
      | otherwise = Right q

-- | Default case-insensitive regex matching dealing fee accounts (@^expenses:fees@).
defaultFeesRegex :: Regexp
defaultFeesRegex = toRegexCI' "^expenses:fees"

-- | Default case-insensitive regex matching Stamp Duty / SDRT accounts (@^expenses:taxes@).
defaultStampDutyRegex :: Regexp
defaultStampDutyRegex = toRegexCI' "^expenses:taxes"

-- | Case-insensitive regex matching stock split / corporate restructuring accounts (@^equity:splits@).
defaultSplitsRegex :: Regexp
defaultSplitsRegex = toRegexCI' "^equity:splits"

-- | Case-insensitive regex matching @income@ or @equity@ accounts (for share grants/vests).
defaultIncomeOrEquityRegex :: Regexp
defaultIncomeOrEquityRegex = toRegexCI' "^(income|equity)(:|$)"

-- | Default case-insensitive regex matching dividend income accounts (@^income:dividends@).
defaultDividendsRegex :: Regexp
defaultDividendsRegex = toRegexCI' "^income:dividends"

-- | Default case-insensitive regex matching interest income accounts (@^income:interest@).
defaultInterestRegex :: Regexp
defaultInterestRegex = toRegexCI' "^income:interest"

-- | Default case-insensitive regex matching foreign withholding tax accounts
-- (@^expenses:(taxes:withholding|government:deductible)@).
defaultWithholdingTaxRegex :: Regexp
defaultWithholdingTaxRegex = toRegexCI' "^expenses:(taxes:withholding|government:deductible)"

-- | When to emit ANSI terminal styling in @-o text@ output.
data ColorMode
  = ColorAuto
  | ColorAlways
  | ColorNever
  deriving (Show, Eq)

-- | Determine whether ANSI escape sequences should be emitted to the given 'Handle',
-- honouring explicit @--colour=always|never@ (or @--color@), the @NO_COLOUR@ and
-- @NO_COLOR@ (<https://no-color.org/>) environment variables, and
-- @ansi-terminal@'s TTY / @TERM=dumb@ / Windows VT check.
resolveUseColor :: Handle -> ColorMode -> IO Bool
resolveUseColor _ ColorAlways = pure True
resolveUseColor _ ColorNever = pure False
resolveUseColor h ColorAuto = do
  mNoColor <- lookupEnv "NO_COLOR"
  mNoColour <- lookupEnv "NO_COLOUR"
  let isNonEmpty = maybe False (not . null)
  if isNonEmpty mNoColor || isNonEmpty mNoColour
    then pure False
    else hNowSupportsANSI h

-- | Runtime configuration parsed from CLI flags (or constructed programmatically).
data Options = Options
  { journalFile :: Maybe FilePath,
    commodities :: [Text],
    targetCurrency :: Text,
    accountQuery :: Query,
    feesAcctRegex :: Regexp,
    stampDutyAcctRegex :: Regexp,
    eriFiles :: [FilePath],
    includeIncome :: Bool,
    dividendsAcctRegex :: Regexp,
    interestAcctRegex :: Regexp,
    withholdingTaxAcctRegex :: Regexp,
    strictMode :: Bool,
    colorMode :: ColorMode,
    outputFormat :: OutputFormat,
    execExternal :: Bool,
    execArgs :: [String]
  }

-- | Default programmatic 'Options' (with 'ColorNever' for deterministic library/test output;
-- CLI invocation defaults @--color@ to 'ColorAuto').
defaultOptions :: Options
defaultOptions =
  Options
    { journalFile = Nothing,
      commodities = [],
      targetCurrency = "£",
      accountQuery = defaultAccountQuery,
      feesAcctRegex = defaultFeesRegex,
      stampDutyAcctRegex = defaultStampDutyRegex,
      eriFiles = [],
      includeIncome = False,
      dividendsAcctRegex = defaultDividendsRegex,
      interestAcctRegex = defaultInterestRegex,
      withholdingTaxAcctRegex = defaultWithholdingTaxRegex,
      strictMode = False,
      colorMode = ColorNever,
      outputFormat = OutputText,
      execExternal = False,
      execArgs = []
    }

-- | Validate @--exec@ / extra positional arguments against the selected 'OutputFormat'.
validateExecOptions :: Options -> Either String ()
validateExecOptions opts
  | not opts.execExternal && not (null opts.execArgs) =
      Left $
        "Unexpected positional arguments: "
          ++ unwords opts.execArgs
          ++ " (pass -x/--exec -- ... to forward extra flags to -o cgt-calc or -o cgtcalc)."
  | opts.execExternal
      && opts.outputFormat `notElem` [OutputKapjiCgtCalc, OutputGallowayCgtCalc] =
      Left "--exec (-x) is only supported with -o cgt-calc or -o cgtcalc."
  | otherwise = Right ()

regexpReader :: ReadM Regexp
regexpReader = eitherReader $ toRegexCI . T.pack

accountQueryReader :: ReadM Query
accountQueryReader = eitherReader (parseAccountQuery . T.pack)

outputFormatReader :: ReadM OutputFormat
outputFormatReader = eitherReader $ \s -> case s of
  "text" -> Right OutputText
  "cgtcalculator.com" -> Right OutputWebCgtCalculator
  "cgt-calc" -> Right OutputKapjiCgtCalc
  "cgtcalc" -> Right OutputGallowayCgtCalc
  "debug" -> Right OutputDebug
  _ -> Left $ "Unknown output format: " ++ s

colorModeReader :: ReadM ColorMode
colorModeReader = eitherReader $ \s -> case s of
  "auto" -> Right ColorAuto
  "always" -> Right ColorAlways
  "never" -> Right ColorNever
  _ -> Left $ "Unknown --colour mode: " ++ s ++ " (expected auto, always, or never)"

showRegexDefault :: Mod f Regexp
showRegexDefault = showDefaultWith (T.unpack . reString)

-- | Accept @hledger@'s global @--debug[=N]@ flag (parsed by @hledger-lib@ via @unsafePerformIO@)
-- so @optparse-applicative@ does not reject it as an unknown option.
hledgerDebugParser :: Parser (Maybe Int)
hledgerDebugParser =
  flag Nothing (Just (1 :: Int)) (long "debug" <> internal)
    <|> optional (option auto (long "debug" <> help "Hledger debug level" <> internal))

-- | Command-line 'Options' parser.
optionsParser :: Parser Options
optionsParser =
  let eriFileHelp =
        "Path to Excess Reported Income (ERI) CSV file or directory (cgt-calc format; repeatable)"
          ++ maybe "" (\p -> " (default: " ++ p ++ ")") defaultEriDir
      buildOptions
        jFile
        comms
        tCurr
        acctQ
        feesRe
        stampRe
        eriFs
        incFlag
        mDivRe
        mIntRe
        mWhtRe
        strictFlag
        colMode
        outFmt
        execExt
        exArgs =
          Options
            { journalFile = jFile,
              commodities = comms,
              targetCurrency = tCurr,
              accountQuery = acctQ,
              feesAcctRegex = feesRe,
              stampDutyAcctRegex = stampRe,
              eriFiles = eriFs,
              includeIncome = incFlag || isJust mDivRe || isJust mIntRe || isJust mWhtRe,
              dividendsAcctRegex = fromMaybe defaultDividendsRegex mDivRe,
              interestAcctRegex = fromMaybe defaultInterestRegex mIntRe,
              withholdingTaxAcctRegex = fromMaybe defaultWithholdingTaxRegex mWhtRe,
              strictMode = strictFlag,
              colorMode = colMode,
              outputFormat = outFmt,
              execExternal = execExt,
              execArgs = exArgs
            }
   in ( buildOptions
          <$> optional
            ( strOption
                ( long "file"
                    <> short 'f'
                    <> help "Path to hledger journal (optional, defaults to LEDGER_FILE or ~/.hledger.journal)"
                    <> metavar "FILE"
                )
            )
          <*> many
            ( T.pack
                <$> strOption
                  ( long "commodity"
                      <> short 'c'
                      <> help "Commodity symbol to include (repeatable; defaults to all non-currency commodities in matched accounts)"
                      <> metavar "SYMBOL"
                  )
            )
          <*> ( T.pack
                  <$> strOption
                    ( long "target-currency"
                        <> help "Target currency for all calculations (e.g. GBP, default: £)"
                        <> value "£"
                        <> metavar "SYMBOL"
                    )
              )
          <*> option
            accountQueryReader
            ( long "account"
                <> short 'a'
                <> help "Account regex or hledger query for taxable assets"
                <> value defaultAccountQuery
                <> showDefaultWith (const (T.unpack defaultAccountQueryText))
                <> metavar "ACCOUNT_QUERY"
            )
          <*> option
            regexpReader
            ( long "fees"
                <> help "Regex for fees accounts"
                <> value defaultFeesRegex
                <> showRegexDefault
                <> metavar "FEES_REGEX"
            )
          <*> option
            regexpReader
            ( long "stamp-duty"
                <> help "Regex for stamp duty accounts"
                <> value defaultStampDutyRegex
                <> showRegexDefault
                <> metavar "STAMP_DUTY_REGEX"
            )
          <*> ( flip (resolveEriFiles defaultEriDir)
                  <$> many
                    ( strOption
                        ( long "eri-file"
                            <> help eriFileHelp
                            <> metavar "PATH"
                        )
                    )
                  <*> switch
                    ( long "no-eri"
                        <> help "Disable built-in default Excess Reported Income (ERI) data"
                        <> maybe internal (const mempty) defaultEriDir
                    )
              )
          <*> switch
            ( long "income"
                <> help "Include per-tax-year dividend, ERI, interest, and foreign withholding tax summaries in -o text output"
            )
          <*> optional
            ( option
                regexpReader
                ( long "dividends"
                    <> help
                      ( "Regex for taxable dividend income accounts (implies --income; default: "
                          ++ T.unpack (reString defaultDividendsRegex)
                          ++ ")"
                      )
                    <> metavar "DIVIDENDS_REGEX"
                )
            )
          <*> optional
            ( option
                regexpReader
                ( long "interest"
                    <> help
                      ( "Regex for taxable interest income accounts (implies --income; default: "
                          ++ T.unpack (reString defaultInterestRegex)
                          ++ ")"
                      )
                    <> metavar "INTEREST_REGEX"
                )
            )
          <*> optional
            ( option
                regexpReader
                ( long "withholding-tax"
                    <> help
                      ( "Regex for foreign withholding tax accounts paired with dividends/interest (implies --income; default: "
                          ++ T.unpack (reString defaultWithholdingTaxRegex)
                          ++ ")"
                      )
                    <> metavar "WHT_REGEX"
                )
            )
          <*> switch
            ( long "strict"
                <> help "Enable strict journal hygiene checks (missing commodity ISINs, offshore ISINs absent from ERI tables) and exit non-zero if any warnings are emitted"
            )
          <*> ( option
                  colorModeReader
                  ( long "colour"
                      <> help "Colourize -o text output: auto, always, never (respects NO_COLOUR / NO_COLOR; default: auto)"
                      <> metavar "WHEN"
                  )
                  <|> option
                    colorModeReader
                    ( long "color"
                        <> internal
                    )
                  <|> pure ColorAuto
              )
          <*> option
            outputFormatReader
            ( long "output"
                <> short 'o'
                <> help "Output format: text, cgtcalculator.com, cgt-calc, cgtcalc, debug (default: text)"
                <> value OutputText
                <> metavar "FORMAT"
            )
          <*> switch
            ( long "exec"
                <> short 'x'
                <> help "Execute the external calculator selected via -o (cgt-calc or cgtcalc) directly with generated input files"
            )
          <*> many
            ( strArgument
                ( metavar "EXEC_ARGS..."
                    <> help "Extra arguments forwarded to the external calculator when --exec is set (pass after --)"
                )
            )
      )
        <* hledgerDebugParser

versionOption :: Parser (a -> a)
versionOption =
  infoOption
    ("hledger-ukcgt " ++ showVersion version)
    (long "version" <> short 'V' <> help "Show version information")

-- | Full CLI 'ParserInfo' including @--version@ and @--help@.
cliParserInfo :: ParserInfo Options
cliParserInfo = info (optionsParser <**> versionOption <**> helper) fullDesc

-- | Resolve the journal file path from explicit @-f@, @LEDGER_FILE@, or @~/.hledger.journal@.
resolveJournalPath :: Maybe FilePath -> IO (Either String FilePath)
resolveJournalPath (Just path) = pure (Right path)
resolveJournalPath Nothing = do
  mLedgerFile <- lookupEnv "LEDGER_FILE"
  case mLedgerFile of
    Just path | not (null path) -> pure (Right path)
    _ -> do
      mHome <- lookupEnv "HOME"
      home <- case mHome of
        Just h | not (null h) -> pure h
        _ -> getHomeDirectory
      let defaultPath = home </> ".hledger.journal"
      exists <- doesFileExist defaultPath
      if exists
        then pure (Right defaultPath)
        else
          pure $
            Left
              "Could not find a journal file. Please specify one with -f, set LEDGER_FILE, or create ~/.hledger.journal."
