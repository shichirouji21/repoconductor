{-# LANGUAGE OverloadedStrings #-}

-- | The scan stays fixed while either its paths or the configured directories
-- move. Check the real Git recorder, not just the count of status calls.
module ScopedDispatchTests (scopedDispatchTests) where

import Control.Exception (bracket_)
import Control.Monad (forM_, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import Sandbox
import System.Directory (createDirectory, doesPathExist, removeFile, renameDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink, removeLink, rename)
import Tags.Format (Origin(..), Record(..), Store(..), decodeStore, encodeStore)
import Tags.Native (fingerprint)
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

scopedDispatchTests :: TestTree
scopedDispatchTests = testGroup "scoped dispatch"
  [ testCase "a broken rule stops Manual and Git until it resolves again" brokenRule
  , testCase "tag review cannot claim a pruned owner and unrelated edits survive reopening" tagReview
  , testCase "the inventory drops inherited Git selectors before its first call" selectors
  , testCase "Git setup in an ignored working directory, Manual in the allowed scan" workingDirectory
  , testCase "a redirected root refuses Update and lazygit, then recovers" redirected
  , testCase "an exclusion appears after Git has answered the ownership question" betweenQueries
  , testCase "the next Manual target becomes excluded while the only slot is busy" queued
  ]

configure :: Sandbox -> FilePath -> IO ()
configure box path = do
  requireInside box "configured directory" path
  write (home box) ".config/repoconductor/config.toml"
    (C.pack ("[discovery]\nignored_paths = ['" ++ path ++ "']\n"))

inventory :: Sandbox -> Call
inventory box = Call (sandboxRoot box) ["rev-parse","--local-env-vars"]

measured :: Sandbox -> [FilePath] -> Assertion
measured box allowed = do
  calls <- recordedCalls box
  filter (== inventory box) calls @?= [inventory box]
  [call | call <- calls, call /= inventory box, notElem (callDirectory call) allowed] @?= []
  refreshes box >>= (@?= sort allowed)

row :: Terminal -> B.ByteString -> [B.ByteString] -> Assertion
row t name expected = do
  actual <- rowOf t name
  assertBool (show actual) (all (flip elem actual) expected)

refusal :: Terminal -> B.ByteString -> Assertion
refusal t reason = do
  settled t [reason]
  frame <- screen t
  when (B.isInfixOf "(D)etails" frame) $ do
    readDetails t [reason]
    send t "d" >> menu t
  raw <- transcript t
  assertBool "the refusal exposed a private path" (not (B.isInfixOf "PRIVATE-" raw))

quit :: Terminal -> Assertion
quit t = send t "q" >> waitExit t >>= (@?= ExitSuccess)

workingDirectory :: Assertion
workingDirectory = withSandbox $ \box -> do
  repo <- repoPath <$> newRepo box "one"
  let cwd = sandboxRoot box </> "PRIVATE-launch"
      environment = productEnvironment box
  createDirectory cwd
  configure box cwd
  program <- productExecutable
  mapM_ (requireSafeRepositories box environment) [cwd, scanRoot box]
  forgetCalls box
  onTerminal environment cwd program ["--path",scanRoot box,"--debug"] $ \t -> do
    menu t
    row t "one" ["failed","err"]
    refusal t "allowed directory"
    act t "f"
    settled t ["Fetch | err"]
    refusal t "allowed directory"
    manualByMenu t "if [ -t 0 ] || read x; then exit 91; fi; pwd > \"$HOME/ran\""
    readFile (home box </> "ran") >>= (@?= repo ++ "\n")
    row t "one" ["failed","err"]
    refusal t "allowed directory"
    quit t
  recordedCalls box >>= (@?= [])
  -- Only the launch directory changes.
  withProduct box ["--debug"] $ \t -> do
    menu t
    row t "one" ["main","ok"]
    measured box [repo]
    quit t

redirected :: Assertion
redirected = withSandbox $ \box -> do
  first <- newRepo box "one"
  hidden <- newClone box first "PRIVATE-replacement"
  requireSafeRepositories box (productEnvironment box) hidden
  configure box hidden
  let root = sandboxRoot box </> "chosen"
      marker = home box </> "interactive"
      point path = createSymbolicLink path (root ++ "-new") >> rename (root ++ "-new") root
  point (repoPath first)
  writeProgram (sandboxRoot box </> "bin/lazygit")
    ["#!/bin/sh", "test -t 0 && pwd >> \"$HOME/interactive\""]
  original <- snapshotWithGitDirectory box hidden
  forgetCalls box
  withProductOn box [] root ["--debug"] $ \t -> do
    menu t
    row t "chosen" ["main","ok"]
    measured box [repoPath first]
    point hidden
    forM_ [send t "u" >> menu t, act t "l"] $ \action -> do
      forgetCalls box
      action
      row t "chosen" ["main","stale","err"]
      refusal t "discovery exclusions"
      recordedCalls box >>= (@?= [inventory box])
      doesPathExist marker >>= (@?= False)
    settled t ["lazygit | err"]
    point (repoPath first)
    forgetCalls box
    act t "l"
    readFile marker >>= (@?= repoPath first ++ "\n")
    measured box [repoPath first]
    row t "chosen" ["main","ok"]
    quit t
  snapshotWithGitDirectory box hidden >>= assertUnchanged "ignored replacement" original

-- Git has already looked up and reported the correct worktree.
-- Hold the wrapper while an initially absent rule starts pointing at that
-- worktree. The row, its marker and the answer from Git never change.
betweenQueries :: Assertion
betweenQueries = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "one"
  let rule = sandboxRoot box </> "PRIVATE-future"
      ownership = Call path ["rev-parse","--show-ref-format","--is-inside-work-tree","--show-cdup","--absolute-git-dir"]
      checkCalls = do
        calls <- recordedCalls box
        filter (/= inventory box) calls @?= [ownership]
        length calls @?= 2
  configure box rule
  installGitWrapper box
    [ "if [ \"$1 $2\" = 'rev-parse --show-ref-format' ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  exec \"$root/bin/hold-manual\""
    , "fi" ]
  withProduct box ["--no-startup-refresh","--debug"] $ \t -> do
    menu t
    recordedCalls box >>= (@?= [])
    bracket_ (holdCommand box "manual") (releaseCommand box "manual") $ do
      send t "u"
      waitHeld box "manual" 1 >>= (@?= [path])
      checkCalls
      createSymbolicLink path rule
      stillHeld box "manual"
    menu t
    endedByRelease box "manual"
    row t "one" ["failed","err"]
    refusal t "discovery exclusions"
    checkCalls
    removeLink rule
    forgetCalls box
    send t "u" >> menu t
    measured box [path]
    row t "one" ["main","ok"]
    quit t

queued :: Assertion
queued = withSandbox $ \box -> do
  a <- repoPath <$> newRepo box "a"
  second <- newRepo box "b"
  c <- repoPath <$> newRepo box "c"
  hidden <- newClone box second "PRIVATE-queued"
  requireSafeRepositories box (productEnvironment box) hidden
  let b = repoPath second
      saved = sandboxRoot box </> "saved"
      marker = home box </> "ran"
  configure box hidden
  forgetCalls box
  withProduct box ["--jobs","1","--no-startup-refresh","--debug"] $ \t -> do
    menu t
    recordedCalls box >>= (@?= [])
    promptBy t [("a","(M)anual"),("m","Command:")]
    bracket_ (holdCommand box "manual") (releaseCommand box "manual") $ do
      send t "hold-manual && pwd >> \"$HOME/ran\"\r"
      waitHeld box "manual" 1 >>= (@?= [a])
      doesPathExist marker >>= (@?= False)
      renameDirectory b saved
      createSymbolicLink hidden b
      stillHeld box "manual"
    menu t
    endedByRelease box "manual"
    lines <$> readFile marker >>= (@?= [a,c])
    measured box [a,c]
    row t "b" ["failed","err"]
    refusal t "discovery exclusions"
    -- Repair only status. The independent action refusal must survive.
    removeLink b
    renameDirectory saved b
    forgetCalls box
    send t "u" >> menu t
    measured box [a,b,c]
    row t "b" ["main","ok","err"]
    refusal t "discovery exclusions"
    removeFile marker
    forgetCalls box
    manualByMenu t "pwd >> \"$HOME/ran\""
    lines <$> readFile marker >>= (@?= [a,b,c])
    measured box [a,b,c]
    row t "b" ["main","ok"]
    rowOf t "b" >>= assertBool "a later success must replace the refusal" . notElem "err"
    quit t

tagReview :: Assertion
tagReview = withSandbox $ \box -> do
  _ <- newRepo box "one/twin"
  other <- repoPath <$> newRepo box "hidden/twin"
  old <- repoPath <$> newRepo box "hidden/archive"
  safe <- repoPath <$> newRepo box "safe"
  original <- fingerprint old
  added <- fingerprint safe
  let file = home box </> ".config/repoconductor/tags.shi"
      kept = [Bound old original ["preserved"], Pending Tuple other ["other"], Pending Slash "twin" ["old"]]
  bytes <- either assertFailure return (encodeStore kept)
  configure box (scanRoot box </> "hidden")
  B.writeFile file bytes
  forgetCalls box
  withProduct box ["--no-startup-refresh"] $ \t -> do
    menu t
    filterBy t "n" "twin"
    send t "t" >> waitFor t "(V)iew" >> waitKeyRead t
    send t "v" >> menu t
    settled t ["more than one possible owner"]
    addDashboardTag t "never"
    settled t ["Tags not saved"]
    B.readFile file >>= (@?= bytes)
    clearFilters t
    filterBy t "n" "safe"
    addDashboardTag t "new"
    row t "safe" ["new"]
    quit t
  updated <- B.readFile file
  decodeStore updated @?= Right (Store False (kept ++ [Bound safe added ["new"]]))
  removeFile (home box </> ".config/repoconductor/config.toml")
  withProduct box ["--no-startup-refresh"] $ \t -> do
    menu t
    row t "archive" ["preserved"]
    row t "safe" ["new"]
    quit t
  B.readFile file >>= (@?= updated)
  recordedCalls box >>= (@?= [])

selectors :: Assertion
selectors = withSandbox $ \box -> do
  one <- newRepo box "one"
  hidden <- newClone box one "PRIVATE-store"
  configure box hidden
  installGitWrapper box
    [ "if [ -n \"$GIT_DIR$GIT_WORK_TREE$GIT_COMMON_DIR\" ]; then : > \"$root/unsafe\"; exit 92; fi" ]
  let store = hidden </> ".git"
      inherited = [("GIT_DIR",store),("GIT_COMMON_DIR",store),("GIT_WORK_TREE",hidden)]
  requireSafeRepositories box (productEnvironment box) hidden
  forgetCalls box
  withProductOn box inherited (scanRoot box) [] $ \t -> do
    menu t
    row t "one" ["main","ok"]
    measured box [repoPath one]
    quit t
  doesPathExist (sandboxRoot box </> "unsafe") >>= (@?= False)

brokenRule :: Assertion
brokenRule = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "one"
  let future = sandboxRoot box </> "PRIVATE-future"
      target = sandboxRoot box </> "target"
      marker = home box </> "ran"
      command = "pwd >> \"$HOME/ran\""
  configure box future
  forgetCalls box
  withProduct box ["--debug"] $ \t -> do
    menu t
    measured box [path]
    createSymbolicLink target future
    forgetCalls box
    manualByMenu t command
    row t "one" ["stale", "err"]
    doesPathExist marker >>= (@?= False)
    refusal t "discovery exclusions"
    recordedCalls box >>= (@?= [])
    createDirectory target
    manualByMenu t command
    readFile marker >>= (@?= path ++ "\n")
    measured box [path]
    row t "one" ["main","ok"]
    quit t
