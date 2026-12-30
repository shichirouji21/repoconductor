{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad (unless, when)
import Control.Monad.State (evalStateT)
import Dashboard (emptyResults)
import qualified Taggy
import qualified Exclusions
import qualified Journal
import Core (runConductor, ConductorState(..))
import Data.List (isPrefixOf)
import Data.Version (showVersion)
import Options.Applicative
import Paths_repoconductor (version)
import Publish.Text (Charset(..), pathBytes, showName)
import System.Directory (doesDirectoryExist)
import System.Exit (die)
import System.IO (hGetEncoding, stderr)
import Types (RepoFilters(..), ConductorOptions(..), defaultOptions)

data ConductorCommand = RunConductor ConductorOptions

versionString :: String
versionString = "repoconductor " ++ showVersion version

versionOption :: Parser (a -> a)
versionOption =
  infoOption versionString
    ( long "version"
   <> short 'V'
   <> help "Show version and exit" )

optionsParser :: Parser ConductorOptions
optionsParser = ConductorOptions
  <$> optional (strOption
        ( long "path"
       <> short 'p'
       <> metavar "DIR"
       <> help "Scan DIR instead of the current working directory" ))
  <*> flag True False
        ( long "no-recurse"
       <> help "Use the root if it has .git, otherwise check only immediate children" )
  <*> optional (option auto
        ( long "jobs"
       <> short 'j'
       <> metavar "N"
       <> help "Maximum concurrent repository jobs (default: max(4, capabilities * 2))" ))
  <*> flag True False
        ( long "no-startup-refresh"
       <> help "Skip the initial status refresh" )
  <*> switch
        ( long "debug"
       <> help "Show extra diagnostics. Successful Manual output stays in Journal" )

conductorCommandParser :: Parser ConductorCommand
conductorCommandParser = RunConductor <$> optionsParser

-- The shell can pass a tilde through even when it would expand it as a
-- separate word. A literal directory has priority. Never pick another root.
checkPath :: FilePath -> IO ()
checkPath path = when (path == "~" || "~/" `isPrefixOf` path) $ do
  directory <- doesDirectoryExist path
  unless directory $ do
    encoding <- hGetEncoding stderr
    let charset = if fmap show encoding == Just "UTF-8" then Utf8 else AsciiOnly
    die $ "Cannot resolve " ++ showName charset (pathBytes path) ++ " as a directory. "
       ++ "RepoConductor received a literal ~. For a directory under your home, "
       ++ "use --path \"$HOME/x\" and replace x with the directory name."

main :: IO ()
main = do
  parsedCommand <- execParser opts
  case parsedCommand of
    RunConductor userOptions -> do
      mapM_ checkPath (optionPath userOptions)
      rules <- Exclusions.load >>= either die return
      evalStateT runConductor (initialState rules userOptions)
  where
    opts = info (helper <*> versionOption <*> conductorCommandParser)
      ( fullDesc
     <> progDesc "Manage multiple Git repositories from a terminal dashboard"
     <> footer "Scan only trusted directories. By default the scan includes hidden directories and Git can run configured programs during refresh."
     <> header   ("RepoConductor " ++ showVersion version ++ " - multi-repo dashboard") )
    initialState rules userOptions = ConductorState {
      repoMap      = mempty,
      numbers      = mempty,
      history      = Journal.empty,
      tagScan      = Taggy.Scan rules mempty mempty mempty mempty,
      filters      = RepoFilters {
        filterDirty = False,
        filterName = mempty,
        filterBranch = mempty,
        filterTag = mempty
      },
      mode         = "normal",
      scanRoot     = mempty,
      notice       = Nothing,
      tagWarning   = Nothing,
      noGit        = Nothing,
      outcomes     = emptyResults,
      faults       = [],
      options      = mergeOptions userOptions
    }
    -- Allow --no-recurse / --no-startup-refresh to coexist with the flag-based
    -- defaults from defaultOptions for any future fields not yet covered.
    mergeOptions userOptions = defaultOptions {
        optionPath           = optionPath userOptions
      , optionRecurse        = optionRecurse userOptions
      , optionJobs           = optionJobs userOptions
      , optionStartupRefresh = optionStartupRefresh userOptions
      , optionDebug          = optionDebug userOptions
      }
