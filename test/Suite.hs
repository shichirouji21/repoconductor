module Main (main) where

import CaptureTests (captureHost, captureTests, isolationWorker)
import DiscoveryTests (discoveryTests)
import DashboardTests (dashboardTests)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding, setLocaleEncoding)
import BindingTests (bindingTests)
import AuthTests (authTests)
import TransportTests (transportTests)
import InterruptTests (interruptTests)
import PublicationJobs (publicationJobs)
import ParallelTests (parallelTests)
import JobsTests (jobTests)
import MenuTests (menuTests, menuHost)
import OS (getAcknowledgedKey, getKeyAtQuestion)
import System.Environment (getArgs, lookupEnv)
import System.Posix.Types (Fd(..))
import Sandbox (withSharedTools)
import SandboxTests (commitHost, sandboxTests)
import StatusTerminalTests (statusTerminalTests)
import StatusTests (statusTests)
import TagEditorTests (tagEditorTests)
import TagReadTests (tagReadTests)
import TagDashboardTests (tagDashboardTests)
import TagProcessTests (tagWorker)
import TerminalTests (freshKeyHost, keepProgram, terminalTests)
import Test.Tasty
import UnitTests (unitTests)

-- | The test runner. It also starts itself for small programs that a test has to run in a process of their own.
main :: IO ()
main = do
  -- GHC takes UTF-8 on macOS whatever the locale says. A test that is about another encoding names it here, before
  -- the first string is decoded.
  lookupEnv "REPOCONDUCTOR_SUITE_ENCODING" >>= mapM_ (\name -> do
    mkTextEncoding name >>= setLocaleEncoding
    mkTextEncoding (name ++ "//ROUNDTRIP") >>= setFileSystemEncoding
    mkTextEncoding (name ++ "//IGNORE") >>= setForeignEncoding)
  arguments <- getArgs
  case arguments of
    -- launch.c does this before the runtime starts. With the threads of the runtime it would not be safe.
    "--exec-on-terminal" : _            -> ioError (userError "launch.c did not run")
    "--menu-host" : program : args      -> menuHost program args
    "--tag-worker" : args               -> tagWorker args
    ["--fresh-key-host", directory]     -> freshKeyHost getKeyAtQuestion directory
    ["--linux-key-host", directory]     -> freshKeyHost getAcknowledgedKey directory
    "--keep-program" : directory : rest -> keepProgram directory rest
    ["--commit-host", directory]        -> commitHost directory
    ["--capture-host", mode]             -> captureHost mode
    ["--capture-isolation-worker", mode, descriptor, terminal] ->
      isolationWorker mode (Fd (read descriptor)) terminal
    _ -> withSharedTools $ defaultMain (testGroup "repoconductor"
      [unitTests, dashboardTests, statusTests, sandboxTests, captureTests
      , terminalTests [jobTests, bindingTests, authTests, transportTests, parallelTests, publicationJobs, interruptTests
                      , menuTests, discoveryTests, statusTerminalTests, tagDashboardTests, tagReadTests, tagEditorTests]])
