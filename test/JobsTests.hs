{-# LANGUAGE OverloadedStrings #-}

module JobsTests (jobTests) where

import Control.Exception (finally)
import Control.Monad (forM_, void)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import Sandbox
import System.Directory
import System.FilePath ((</>))
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

jobTests :: TestTree
jobTests = testGroup "Git jobs"
  [ testCase "linked Fetch bypasses a waiting sibling, without giving Git the tty" $
      withSandbox $ \box -> do
        a <- newRepo box "a"
        b <- newRepo box "b"
        let path = repoPath a
            second = scanRoot box </> "aa"
        void $ fixtureGit box path ["worktree", "add", "-qb", "side", second, "origin/main"]
        forM_ [a,b] $ \repo -> advanceRemote box repo "advanced\n"
        holdCommand box "fetch"
        withProduct box ["--no-startup-refresh","--jobs","2"] $ \t -> do
          menu t
          start t "f"
          entered <- waitHeld box "fetch" 2 `finally` releaseCommand box "fetch"
          menu t
          endedByRelease box "fetch"
          calls <- recordedCalls box
          sort [p | Call p ["fetch"] <- calls] @?= sort [path,second,repoPath b]
          entered @?= sort [path,repoPath b]
          forM_ [a,b] $ \repo -> do
            want <- fixtureGit box (repoRemote repo) ["rev-parse","main"]
            fixtureGit box (repoPath repo) ["rev-parse","origin/main"] >>= (@?= want)
          doesFileExist (sandboxRoot box </> "given-the-terminal") >>= (@?= False)
  , testCase "a queued same-name replacement cannot inherit Fetch" $ withSandbox $ \box -> do
      first <- newRepo box "a"
      other <- newRepo box "b"
      forM_ [first,other] $ \repo -> advanceRemote box repo "advanced\n"
      let backup = sandboxRoot box </> "held"
      holdCommand box "fetch"
      withProduct box ["--no-startup-refresh","--jobs","1"] $ \t -> do
        menu t
        start t "f"
        (queued,old) <- flip finally (releaseCommand box "fetch") $ do
          entered <- waitHeld box "fetch" 1
          let repo = if repoPath first `elem` entered then other else first
              path = repoPath repo
          renameDirectory path backup
          void $ cloneOf box (repoRemote repo) path
          requireSafeRepositories box (productEnvironment box) path
          advanceRemote box repo "another\n"
          prev <- fixtureGit box path ["rev-parse","origin/main"]
          pure (path,prev)
        menu t
        endedByRelease box "fetch"
        calls <- recordedCalls box
        [p | Call p ["fetch"] <- calls, p == queued] @?= []
        fixtureGit box queued ["rev-parse","origin/main"] >>= (@?= old)
        settled t ["Fetch | err","changed"]
  , testCase "ordinary diagnostics mask prefixed URLs before either display" $ withSandbox $ \box -> do
      void $ newRepo box "ordinary"
      installGitWrapper box
        [ "if [ \"$1\" = fetch ]; then"
        , "  echo 'error: refused url=https://sample:PRIVATE-OUT@host/path?token=QUERY-OUT'"
        , "  echo 'fatal: credential failure (https://PRIVATE-ERR@host/path?token=QUERY-ERR)' >&2"
        , "  exit 78; fi" ]
      withProduct box ["--debug"] $ \t -> do
        menu t
        act t "f"
        settled t ["Fetch | err","refused","credential failure"]
        void $ linesOfDetails t
        raw <- transcript t
        forM_ ["PRIVATE-","QUERY-"] $ \marker -> assertBool (C.unpack marker) (not (marker `B.isInfixOf` raw))
  ]

start :: Terminal -> B.ByteString -> IO ()
start t key = do
  send t "a"
  waitFor t "(C)ommit & Push"
  waitKeyRead t
  send t key
