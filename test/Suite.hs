module Main (main) where

import Candidate (commitHost)
import System.Environment (getArgs)
import Sandbox (withSharedTools)
import SandboxTests (sandboxTests)
import Terminal (execOnTerminal)
import TerminalTests (freshKeyHost, terminalTests)
import Test.Tasty
import UnitTests (unitTests)

-- | The test runner. It also starts itself for small programs that a test has to run in a process of their own.
main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    "--exec-on-terminal" : rest         -> execOnTerminal rest
    ["--fresh-key-host", directory]     -> freshKeyHost directory
    ["--commit-host", directory]        -> commitHost directory
    _ -> withSharedTools $ defaultMain (testGroup "repoconductor" [unitTests, sandboxTests, terminalTests])
