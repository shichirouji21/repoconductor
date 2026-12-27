{-# LANGUAGE OverloadedStrings #-}

-- | The scan through the command line, including paths the shell leaves alone.
module DiscoveryTests (discoveryTests) where

import Control.Monad (forM_, void)
import qualified Data.ByteString as B
import Data.List (isInfixOf, sort)
import System.Directory
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink, setFileTimes)
import System.Process (CreateProcess(..), readCreateProcessWithExitCode)
import Sandbox
import StatusTerminalTests (rowsOf)
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

discoveryTests :: TestTree
discoveryTests = testGroup "discovery"
  [ testCase "the first marker on each branch and the whole action selection" scan
  , testCase "a linked worktree and a marker Git cannot use both stop descent" markers
  , testCase "startup and Update run configured programs even on a hidden path" helpers
  , testCase "a cancelled preview has already asked Git about the files" preview
  , testCase "unexpanded home arguments that cannot name a directory" badPaths
  , testCase "a literal directory wins even with another repository under home" literalPaths ]

-- The normal launcher supplies --path. Here the exact options (or none) are the subject.
-- The working directory and the private home can both contain repositories.
launch :: Sandbox -> [String] -> (Terminal -> IO ()) -> IO ()
launch sandbox args check = do
  program <- productExecutable
  let environment = productEnvironment sandbox
  mapM_ (requireSafeRepositories sandbox environment) [scanRoot sandbox, home sandbox]
  forgetCalls sandbox
  onTerminal environment (scanRoot sandbox) program args $ \terminal -> do
    menu terminal
    check terminal
    send terminal "q"
    waitExit terminal >>= (@?= ExitSuccess)

scan :: Assertion
scan = withSandbox $ \sandbox -> do
  [parent, hidden, deep, nested] <- mapM (fmap repoPath . newRepo sandbox)
    ["parent", ".archive/hidden", "a/b/c/deep", "parent/nested"]
  source <- newRepo sandbox "source"
  outside <- newClone sandbox source "outside"
  let alias = scanRoot sandbox </> "alias"
  createSymbolicLink outside alias
  requireSafeRepositories sandbox (productEnvironment sandbox) alias
  let run args names paths = launch sandbox args $ \terminal -> do
        sort . concatMap (take 1) <$> rowsOf terminal >>= (@?= sort names)
        refreshes sandbox >>= (@?= sort paths)
      immediate = [parent, repoPath source]
      allPaths = immediate ++ [hidden, deep]
  launch sandbox [] $ \terminal -> do
    rowsOf terminal >>= (@?= [["hidden", "main", "ok"], ["deep", "main", "ok"],
                              ["parent", "main", "changed", "1"], ["source", "main", "ok"]])
    refreshes sandbox >>= (@?= sort allPaths)
    forgetCalls sandbox
    filterBy terminal "n" "!source"
    manualByMenu terminal "printf '%s' \"$PWD\" > \"$HOME/${PWD##*/}\""
    sort <$> listDirectory (home sandbox) >>= (@?= ["deep", "hidden", "parent"])
    forM_ [("deep", deep), ("hidden", hidden), ("parent", parent)] $ \(name, path) ->
      readFile (home sandbox </> name) >>= (@?= path)
    refreshes sandbox >>= (@?= sort [parent, hidden, deep])
  run ["--no-recurse"] ["parent", "source"] immediate
  forM_ [[], ["--no-recurse"]] $ \options -> do
    run (["--path", parent] ++ options) ["parent"] [parent]
    run (["-p", "alias"] ++ options) ["alias"] [outside]
  -- A positive control for the repository that was inside the first one.
  run ["-p", nested] ["nested"] [nested]

markers :: Assertion
markers = withSandbox $ \sandbox -> do
  source <- newRepo sandbox "source"
  let linked = scanRoot sandbox </> "linked"
  _ <- fixtureGit sandbox (repoPath source) ["worktree", "add", "-q", "--detach", linked]
  doesFileExist (linked </> ".git") >>= (@?= True)
  _ <- newRepo sandbox "linked/below"
  createDirectoryIfMissing True (scanRoot sandbox </> "invalid/.git")
  _ <- newRepo sandbox "invalid/inside"
  launch sandbox [] $ \terminal -> do
    rowsOf terminal >>= (@?= [["invalid", "failed", "?", "?", "?", "err"],
                              ["linked", "HEAD", "detached", "-", "-", "1"], ["source", "main", "ok"]])
    refreshes sandbox >>= (@?= [linked, repoPath source])

-- The filter lowercases the contents of a. A size change can bypass it entirely,
-- so change just the case or a single letter and give each write a distinct mtime.
configured :: Sandbox -> IO FilePath
configured sandbox = do
  path <- repoPath <$> newRepo sandbox ".archive/project"
  let git = void . fixtureGit sandbox path
      monitor = sandboxRoot sandbox </> "monitor"
  writeProgram monitor
    ["#!/bin/sh", "echo \"$1\" > \"$HOME/monitored\"", "printf 'token\\000/\\000'"]
  git ["config", "core.fsmonitorHookVersion", "2"]
  git ["config", "core.fsmonitor", monitor]
  git ["config", "filter.lower.clean", "echo lower > \"$HOME/filtered\" && tr A-Z a-z"]
  git ["config", "filter.lower.required", "true"]
  write path ".git/info/attributes" "a filter=lower\n"
  edit path "ONE\n" 1
  fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "")
  ran sandbox
  return path

edit :: FilePath -> B.ByteString -> Integer -> IO ()
edit path text tick = do
  write path "a" text
  let stamp = fromInteger (1700000000 + tick)
  setFileTimes (path </> "a") stamp stamp

ran :: Sandbox -> Assertion
ran sandbox = forM_ [("monitored", "2\n"), ("filtered", "lower\n")] $ \(name, expected) -> do
  let marker = home sandbox </> name
  B.readFile marker >>= (@?= expected)
  removeFile marker

helpers :: Assertion
helpers = withSandbox $ \sandbox -> do
  path <- configured sandbox
  other <- repoPath <$> newRepo sandbox "other"
  let measured = do
        refreshes sandbox >>= (@?= sort [path, other])
        ran sandbox
  edit path "OnE\n" 2
  launch sandbox [] $ \terminal -> do
    rowsOf terminal >>= (@?= [["project", "main", "ok"], ["other", "main", "ok"]])
    measured
  edit path "TWO\n" 3
  launch sandbox ["--no-startup-refresh"] $ \terminal -> do
    rowsOf terminal >>= (@?= [["project", "not", "read", "?", "?", "?"], ["other", "not", "read", "?", "?", "?"]])
    send terminal "U" >> menu terminal
    addDashboardTag terminal "github"
    filterBy terminal "n" "other"
    rowsOf terminal >>= (@?= [["other", "not", "read", "?", "?", "?", "github"]])
    recordedCalls sandbox >>= (@?= [])
    forM_ ["filtered", "monitored"] $ \name -> doesPathExist (home sandbox </> name) >>= (@?= False)
    -- Update should still use the original scan, even with a new neighbor.
    late <- newRepo sandbox "late"
    requireSafeRepositories sandbox (productEnvironment sandbox) (repoPath late)
    send terminal "u" >> menu terminal
    measured
    clearFilters terminal
    rowsOf terminal >>= (@?= [["project", "main", "changed", "1", "github"], ["other", "main", "ok", "github"]])

preview :: Assertion
preview = withSandbox $ \sandbox -> do
  path <- configured sandbox
  edit path "TWO\n" 2
  before <- snapshotWithGitDirectory sandbox path
  -- The snapshot itself uses Git. Count only effects from the preview.
  forM_ ["filtered", "monitored"] $ \name -> removePathForcibly (home sandbox </> name)
  let asked = do
        calls <- recordedCalls sandbox
        [dir | Call dir ("--no-optional-locks" : "status" : _) <- calls] @?= [path]
        refreshes sandbox >>= (@?= [])
        writingCalls calls @?= []
        forgetCalls sandbox
  launch sandbox ["--no-startup-refresh"] $ \terminal -> do
    recordedCalls sandbox >>= (@?= [])
    _ <- ask terminal "review"
    asked
    ran sandbox
    send terminal "u"
    _ <- question terminal
    asked
    -- Leave the clean filter's marker in place through cancellation.
    B.readFile (home sandbox </> "filtered") >>= (@?= "lower\n")
    send terminal "n" >> menu terminal
    ran sandbox
    rowsOf terminal >>= (@?= [["project", "not", "read", "?", "?", "?"]])
    recordedCalls sandbox >>= (@?= [])
    snapshotWithGitDirectory sandbox path >>= assertUnchanged "preview and cancellation" before
    settled terminal ["Commit & Push cancelled.\nRepoConductor did not stage, commit or push."]
  -- When the whole notice cannot fit, keep the reason on the dashboard.
  withProductWindow 11 54 sandbox ["--no-startup-refresh"] $ \terminal -> do
    menu terminal
    _ <- ask terminal "review"
    send terminal "x" >> menu terminal
    settled terminal ["Commit & Push cancelled.", "(D)etails"]
    frame <- screen terminal
    assertBool (show frame) (screenLineCount 54 frame < 11)
    readDetails terminal ["Commit & Push cancelled.", "RepoConductor did not stage, commit or push."]
    send terminal "q"
    waitExit terminal >>= (@?= ExitSuccess)

forms :: [[String]]
forms = [["--path=~/x"], ["-p~/x"], ["--path", "~/x"]]

badPaths :: Assertion
badPaths = withSandbox $ \sandbox -> do
  program <- productExecutable
  let environment = productEnvironment sandbox
      root = scanRoot sandbox
      run args = do
        mapM_ (requireSafeRepositories sandbox environment) [root, home sandbox]
        result <- readCreateProcessWithExitCode
          (fixtureProcess program args) { cwd = Just root, env = Just environment } ""
        recordedCalls sandbox >>= (@?= [])
        return result
      refused name args = do
        (code, out, err) <- run args
        (code, out) @?= (ExitFailure 1, "")
        assertBool err (all (`isInfixOf` err) [name, "literal", "--path \"$HOME/x\""])
      empty path = run ["--path", path] >>= (@?= (ExitSuccess, "No Git repositories found under " ++ path ++ "\n", ""))
  forM_ forms (refused "~/x")
  refused "~" ["-p", "~"]
  forM_ ["missing", "~name", "./~/x"] empty
  createDirectory (root </> "~")
  empty "~"
  createDirectory (root </> "~/x")
  empty "~/x"
  write root "~/a file" ""
  refused "~/a file" ["--path", "~/a file"]
  requireInside sandbox "a dangling link" (root </> "missing")
  createSymbolicLink (root </> "missing") (root </> "~/broken")
  refused "~/broken" ["--path", "~/broken"]
  refused "~/bad\\x1b\\n" ["--path", "~/bad\ESC\n"]

literalPaths :: Assertion
literalPaths = withSandbox $ \sandbox -> do
  repo <- newRepo sandbox "~/x/literal"
  expanded <- cloneOf sandbox (repoRemote repo) (home sandbox </> "x/expanded")
  let alias = scanRoot sandbox </> "~/alias"
      check args name path = launch sandbox args $ \terminal -> do
        rowsOf terminal >>= (@?= [[name,"main", "ok"]])
        refreshes sandbox >>= (@?= [path])
  createSymbolicLink (scanRoot sandbox </> "~/x") alias
  requireSafeRepositories sandbox (productEnvironment sandbox) alias
  forM_ (forms ++ [["-p", "./~/x"], ["--path=~/alias"], ["--path", "~"]]) $ \args ->
    check args "literal" (repoPath repo)
  check ["--path", home sandbox </> "x"] "expanded" expanded
