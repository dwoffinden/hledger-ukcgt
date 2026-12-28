#!/usr/bin/env -S nix develop --command runhaskell

-- | Validate, package, test in an isolated unpack directory, and upload a
-- Hackage package candidate (never publishes directly; review and publish at
-- @https://hackage.haskell.org/package/<pkg>-<ver>/candidate@).
module Main (main) where

import Control.Monad (unless, when)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe, listToMaybe)
import Options.Applicative
  ( Parser,
    execParser,
    fullDesc,
    help,
    helper,
    info,
    long,
    metavar,
    optional,
    progDesc,
    short,
    strOption,
    switch,
    (<**>),
  )
import System.Directory
  ( createDirectoryIfMissing,
    doesFileExist,
    listDirectory,
    setCurrentDirectory,
    withCurrentDirectory,
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess), die)
import System.FilePath ((</>))
import System.IO
  ( BufferMode (LineBuffering),
    hClose,
    hPutStrLn,
    hSetBuffering,
    openBinaryTempFileWithDefaultPermissions,
    stderr,
    stdout,
  )
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcess, readProcessWithExitCode)

data Options = Options
  { dryRun :: Bool,
    allowUntagged :: Bool,
    force :: Bool,
    passEntry :: Maybe String
  }

optionsParser :: Parser Options
optionsParser =
  Options
    <$> switch
      ( long "dry-run"
          <> short 'n'
          <> help "Run cabal check, sdist, and isolated tarball tests without uploading"
      )
    <*> switch
      ( long "allow-untagged"
          <> help "Allow uploading a clean commit when HEAD is not on tag v<version>"
      )
    <*> switch
      ( long "force"
          <> short 'f'
          <> help "Allow uploading even with dirty packaged files or untagged HEAD"
      )
    <*> optional
      ( strOption
          ( long "pass"
              <> short 'p'
              <> metavar "ENTRY"
              <> help "pass(1) entry containing Hackage auth token (default: hackage.haskell.org/token)"
          )
      )

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

stripSuffix :: String -> String -> Maybe String
stripSuffix suffix s = reverse <$> stripPrefix (reverse suffix) (reverse s)

ensureRepoRoot :: IO ()
ensureRepoRoot = do
  here <- doesFileExist "hledger-ukcgt.cabal"
  unless here $ do
    root <- trim <$> readProcess "git" ["rev-parse", "--show-toplevel"] ""
    setCurrentDirectory root

readCabalVersion :: IO String
readCabalVersion = do
  src <- readFile "hledger-ukcgt.cabal"
  let matches =
        [ trim rest
        | line <- lines src,
          Just rest <- [stripPrefix "version:" (dropWhile isSpace line)],
          not (null (trim rest))
        ]
  case listToMaybe matches of
    Just ver -> pure ver
    Nothing -> die "Could not parse 'version:' from hledger-ukcgt.cabal."

packagedPaths :: [FilePath]
packagedPaths =
  [ "app",
    "src",
    "test",
    "examples",
    "README.md",
    "CHANGELOG.md",
    "LICENSE",
    "hledger-ukcgt.cabal"
  ]

verifyGitState :: Options -> String -> IO ()
verifyGitState opts ver = do
  let report msg
        | dryRun opts || force opts = hPutStrLn stderr ("==> Warning: " ++ msg)
        | otherwise = die msg

  (_, statusOut, _) <-
    readProcessWithExitCode "git" (["status", "--porcelain", "--"] ++ packagedPaths) ""
  unless (null (trim statusOut)) $
    report
      ( "Packaged paths have uncommitted or untracked changes (commit/stash or pass --force):\n"
          ++ dropWhileEnd isSpace statusOut
      )

  unless (allowUntagged opts) $ do
    let tagName = "v" ++ ver
    (headCode, headOut, _) <- readProcessWithExitCode "git" ["rev-parse", "HEAD"] ""
    (tagCode, tagOut, _) <-
      readProcessWithExitCode
        "git"
        ["rev-parse", "--verify", "--quiet", "refs/tags/" ++ tagName ++ "^{commit}"]
        ""
    let headSha = trim headOut
        tagSha = trim tagOut
    case (headCode, tagCode) of
      (ExitSuccess, ExitSuccess)
        | headSha == tagSha -> pure ()
        | otherwise ->
            report
              ( "HEAD ("
                  ++ take 7 headSha
                  ++ ") does not match tag "
                  ++ tagName
                  ++ " ("
                  ++ take 7 tagSha
                  ++ ") — checkout "
                  ++ tagName
                  ++ " or pass --allow-untagged."
              )
      _ ->
        report
          ( "Git tag "
              ++ tagName
              ++ " does not exist — tag the release first or pass --allow-untagged."
          )

resolveToken :: Maybe String -> IO String
resolveToken mCliEntry = do
  mEnvTok <- lookupEnv "HACKAGE_TOKEN"
  mEnvEntry <- lookupEnv "HACKAGE_PASS_ENTRY"
  let entry = fromMaybe (fromMaybe "hackage.haskell.org/token" mEnvEntry) mCliEntry
  rawTok <- case mEnvTok of
    Just t | not (null (trim t)) -> pure t
    _ -> readProcess "pass" ["show", entry] ""
  let token = trim (takeWhile (/= '\n') rawTok)
  when (null token) $
    die ("Hackage token is empty (checked HACKAGE_TOKEN and 'pass show " ++ entry ++ "').")
  pure token

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  opts <-
    execParser $
      info
        (optionsParser <**> helper)
        (fullDesc <> progDesc "Build, verify, and upload a Hackage package candidate")

  ensureRepoRoot
  ver <- readCabalVersion
  verifyGitState opts ver

  withSystemTempDirectory "hackage-candidate" $ \tmp -> do
    let sdistDir = tmp </> "sdist"
        unpackDir = tmp </> "unpack"
    createDirectoryIfMissing True sdistDir
    createDirectoryIfMissing True unpackDir

    putStrLn "==> Running cabal check..."
    callProcess "cabal" ["check"]

    putStrLn "==> Building source distribution (sdist)..."
    callProcess "cabal" ["sdist", "--output-directory=" ++ sdistDir]

    tarballs <- filter (".tar.gz" `isSuffixOf`) <$> listDirectory sdistDir
    (tarName, pkgVer) <- case tarballs of
      [t] | Just pv <- stripSuffix ".tar.gz" t -> pure (t, pv)
      _ -> die ("Expected 1 sdist tarball, found " ++ show (length tarballs))
    let tarball = sdistDir </> tarName

    putStrLn ("==> Testing unpacked " ++ tarName ++ " in isolated temp directory...")
    callProcess "tar" ["-xzf", tarball, "-C", unpackDir]
    withCurrentDirectory (unpackDir </> pkgVer) $
      callProcess
        "cabal"
        ["test", "--builddir=" ++ (tmp </> "build"), "--test-show-details=direct"]

    if dryRun opts
      then putStrLn ("==> Dry run succeeded: " ++ pkgVer ++ " verified.")
      else do
        token <- resolveToken (passEntry opts)
        (cabalCfg, h) <- openBinaryTempFileWithDefaultPermissions tmp "cabal.config"
        hClose h
        callProcess "cabal" ["--config-file=" ++ cabalCfg, "user-config", "init", "-f"]
        appendFile cabalCfg ("\ntoken: " ++ token ++ "\n")
        putStrLn ("==> Uploading " ++ pkgVer ++ " as a Hackage candidate...")
        callProcess "cabal" ["--config-file=" ++ cabalCfg, "upload", tarball]
        putStrLn ("==> Candidate: https://hackage.haskell.org/package/" ++ pkgVer ++ "/candidate")
