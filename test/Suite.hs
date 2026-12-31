module Main (main) where

import CaptureTests (captureHost, captureTests, isolationWorker)
import Control.Monad (forM_, unless, when)
import ScopedOperandTests (scopedOperandTests)
import ScopedGitTests (scopedGitTests)
import ScopedDispatchTests (scopedDispatchTests)
import NavigationTests (navigationTests)
import JournalTerminalTests (journalTerminalTests)
import ConfigTests (configTests)
import DiscoveryTests (discoveryTests)
import GitStartTests (gitPathTests, gitStartTests)
import DashboardTests (dashboardTests)
import Foreign.C.Types (CInt)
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
import System.Directory (listDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.Info (os)
import System.Posix.IO (FdOption(CloseOnExec), queryFdOption)
import System.Posix.Process (executeFile)
import System.Posix.Resource
import System.Posix.Signals (Handler(Ignore), installHandler, sigCHLD)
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
import Text.Read (readMaybe)
import UnitTests (unitTests)

-- The process library closes descriptor numbers below the soft limit. A
-- very large limit makes that slow and an unlimited one can defeat it.
-- Match ci/verify.py even under cabal test, before the first fixture pipe.
-- Lowering the limit would move existing high descriptors out of reach.
boundFixtureDescriptors :: IO ()
boundFixtureDescriptors = do
  before <- getResourceLimit ResourceOpenFiles
  let bound = 1024
  wanted <- case softLimit before of
    ResourceLimit n -> return (ResourceLimit (min n bound))
    ResourceLimitInfinity -> return (ResourceLimit bound)
    _ -> die "Cannot determine the open-file limit for the test suite"
  when (softLimit before /= wanted) $ do
    names <- listDirectory (if os == "darwin" then "/dev/fd" else "/proc/self/fd")
    forM_ names $ \name -> case readMaybe name of
      Just n | n >= 0 && n <= toInteger (maxBound :: CInt) ->
        when (n >= bound) $ do
          marked <- queryFdOption (Fd (fromInteger n)) CloseOnExec
          unless marked $ die ("Cannot lower the test suite's open-file limit while descriptor "
                               ++ name ++ " can be inherited. Close it before running the tests.")
      _ -> die "Cannot identify an open descriptor before running the tests"
    setResourceLimit ResourceOpenFiles before { softLimit = wanted }
  actual <- getResourceLimit ResourceOpenFiles
  unless (softLimit actual == wanted && hardLimit actual == hardLimit before) $
    die "Cannot verify the test suite's open-file limit"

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
    "--ignoring-children" : program : rest -> installHandler sigCHLD Ignore Nothing >> executeFile program False rest Nothing
    ["--commit-host", directory]        -> commitHost directory
    ["--capture-host", mode]             -> captureHost mode
    ["--capture-isolation-worker", mode, descriptor, terminal] ->
      isolationWorker mode (Fd (read descriptor)) terminal
    _ -> do
      boundFixtureDescriptors
      withSharedTools $ defaultMain (testGroup "repoconductor"
        [unitTests, gitPathTests, dashboardTests, statusTests, sandboxTests, captureTests
        , terminalTests [jobTests, bindingTests, authTests, transportTests, parallelTests, publicationJobs, interruptTests
                        , menuTests, navigationTests, journalTerminalTests, scopedOperandTests, scopedGitTests, scopedDispatchTests, configTests, discoveryTests, statusTerminalTests, tagDashboardTests, tagReadTests, tagEditorTests, gitStartTests]])
