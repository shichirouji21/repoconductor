{-# LANGUAGE OverloadedStrings #-}

-- | Measure the terminal while a neutral session leader is still there. After
-- its exit the terminal can be gone, or the host can have reset its modes.
module MenuTests (menuTests, menuHost) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, onException, try, tryJust)
import Control.Monad (unless, void, when)
import System.Directory (doesFileExist)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import System.Posix.IO (stdInput)
import System.Posix.Signals (Handler(Catch), installHandler, sigINT, sigKILL, sigTERM, signalProcess)
import System.Posix.Terminal (TerminalMode(EnableEcho, ProcessInput), getTerminalAttributes, terminalMode)
import System.Process (createProcess, getPid, proc)
import System.Timeout (timeout)
import Sandbox
import Terminal
import TerminalTests (menu, productExecutable, rowOf)
import Test.Tasty
import Test.Tasty.HUnit

data End = Quit | CtrlC | Terminate deriving (Eq, Show)

menuTests :: TestTree
menuTests = testGroup "first menu"
  [ testCaseInfo (startup ++ " then " ++ show how) (observe startup args how)
  | (startup, args) <- [("default", []), ("skipped", ["--no-startup-refresh"])]
  , how <- [Quit, CtrlC, Terminate] ]

observe :: String -> [String] -> End -> IO String
observe startup args how = withSandbox $ \sandbox -> do
  _ <- newRepo sandbox "repo"
  self <- getExecutablePath
  program <- productExecutable
  let root = sandboxRoot sandbox
      environment = productEnvironment sandbox
      request name = writeFile (root </> name) ""
      -- Keep draining even if the request itself failed. The host has its
      -- own shorter deadline. Let the original test failure through.
      attempt action = void (try (void action) :: IO (Either SomeException ()))
      cancel terminal = attempt (request "cancel") >> attempt (waitExit terminal)
  requireSafeRepositories sandbox environment (scanRoot sandbox)
  onTerminal environment root self ("--menu-host" : program : "--path" : scanRoot sandbox : args) $ \terminal ->
    (`onException` cancel terminal) $ do
      request "start"
      menu terminal
      rowOf terminal "repo" >>= (@?= if null args then ["repo", "main", "ok"] else ["repo", "not", "read", "?", "?", "?"])
      during <- inputModes terminal
      during @?= (False, False)
      case how of
        Quit -> send terminal "q"
        CtrlC -> interrupt terminal
        Terminate -> request "terminate"
      waitExit terminal >>= (@?= ExitSuccess)
      (before, code, sent, final) <- read <$> readFile (root </> "observation")
      let report = unwords ["First menu", startup, show how, "wait", show code,
                            "(ECHO,ICANON) before/during/after", show [before, during, final]]
          expected = case how of
            Quit -> ExitSuccess
            CtrlC -> ExitFailure (negate (fromIntegral sigINT))
            Terminate -> ExitFailure (negate (fromIntegral sigTERM))
      assertEqual report (True, True) before
      assertEqual report (how == Terminate) sent
      assertEqual report expected code
      -- SIGTERM is an observation. A future restoration is welcome.
      unless sent (assertEqual report before final)
      return report

-- Only this process waits for the dashboard. A caught interrupt, unlike
-- an ignored one, leaves the program free to receive Ctrl-C.
menuHost :: FilePath -> [String] -> IO ()
menuHost program args = do
  _ <- installHandler sigINT (Catch (return ())) Nothing
  let modes = do
        attrs <- getTerminalAttributes stdInput
        return (terminalMode EnableEcho attrs, terminalMode ProcessInput attrs)
      -- The driver installs its cleanup before giving permission to start.
      ready = do
        cancelled <- doesFileExist "cancel"
        started <- doesFileExist "start"
        if cancelled then return False else if started then return True else threadDelay 5000 >> ready
      -- The child can finish between the poll and cleanup. Still wait for it.
      signal child which = getPid child >>= mapM_ (signalProcess which)
      stop child which = void (tryJust (\e -> if isDoesNotExistError e then Just () else Nothing) (signal child which))
      retire (_, _, _, child) = do
        outcome <- exitCode child
        when (outcome == Nothing) $ do
          stop child sigINT
          ended <- timeout 3000000 (awaitExit child)
          when (ended == Nothing) $ stop child sigKILL >> void (awaitExit child)
      watch child = do
        cancelled <- doesFileExist "cancel"
        when cancelled (ioError (userError "driver cancelled"))
        requested <- doesFileExist "terminate"
        ended <- exitCode child
        case ended of
          Just code -> return (code, False)
          Nothing | requested -> do
            signal child sigTERM
            code <- awaitExit child
            return (code, True)
          Nothing -> threadDelay 5000 >> watch child
  start <- timeout 10000000 ready
  when (start == Just True) $ do
    before <- modes
    unless (before == (True, True)) (ioError (userError "unexpected initial terminal modes"))
    bracket (createProcess (proc program args)) retire $ \(_, _, _, child) -> do
      result <- timeout 15000000 (watch child)
      case result of
        Nothing -> ioError (userError "dashboard timed out")
        Just (code, sent) -> do
          final <- modes
          writeFile "observation" (show (before, code, sent, final))
