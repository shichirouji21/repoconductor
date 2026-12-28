{-# LANGUAGE OverloadedStrings #-}

-- | Startup settings through the executable, with a private HOME and a
-- recorder in front of every Git invocation, including the shared preflight.
module ConfigTests (configTests) where

import Control.Exception (bracket_, handle, throwIO)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isControl, toLower)
import Data.List (isInfixOf, sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Sandbox
import StatusTerminalTests (rowsOf)
import System.Directory (createDirectory, createDirectoryIfMissing, doesPathExist, listDirectory, removeDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO.Error (isDoesNotExistError, isPermissionError, tryIOError)
import System.Posix.Files
  ( createNamedPipe, createSymbolicLink, deviceID, fileID, getFileStatus, removeLink, setFileMode )
import System.Process (CreateProcess(..), readCreateProcessWithExitCode)
import Terminal
import TerminalTests (manualByMenu, menu, productExecutable, refreshes, withProduct)
import Test.Tasty
import Test.Tasty.HUnit

configTests :: TestTree
configTests = testGroup "startup exclusions"
  [ testCase "absent, empty and linked settings are read without writes" optional
  , testCase "whole paths, literal characters and both walks" branches
  , testCase "the ignored root, its aliases and descendants exit before Git" roots
  , testCase "case follows this volume" (spellings "Case" "CASE")
  , testCase "normalization follows this volume" (spellings "é" "e\x301")
  , testCase "the file changes only the next session and future directories count" relaunch
  , testCase "syntax, schema and path failures invalidate the whole file" malformed
  , testCase "a missing suffix differs from an unusable directory" paths
  , localOption (mkTimeout 30000000) $
      testCase "a broken link, special file or inaccessible config is not absence" unsuitable
  , testCase "CLI options take precedence and startup diagnostics escape the config path" arguments
  ]

config :: Sandbox -> FilePath
config box = home box </> ".config/repoconductor/config.toml"

settings :: Sandbox -> [FilePath] -> IO ()
settings box names = do
  createDirectoryIfMissing True (takeDirectory (config box))
  B.writeFile (config box) $ T.encodeUtf8 $ T.pack $ unlines $
    ["[discovery]", "ignored_paths = ["] ++ ["  '" ++ name ++ "'," | name <- names] ++ ["]"]

-- The recorder uses Char8 to retain the bytes from the shell. Compare
-- every working directory, including calls a count of statuses would miss.
measured :: Sandbox -> [FilePath] -> Assertion
measured box names = do
  calls <- recordedCalls box
  let expected = map (C.unpack . T.encodeUtf8 . T.pack) names
      preflight = ["rev-parse","--local-env-vars"]
      allowed (Call dir args) = elem dir expected || (dir == sandboxRoot box && args == preflight)
  length [() | Call _ args <- calls, args == preflight] @?= 1
  filter (not . allowed) calls @?= []
  refreshes box >>= (@?= sort expected)

dashboard :: Sandbox -> [String] -> [FilePath] -> (Terminal -> Assertion) -> Assertion
dashboard box args expected check = do
  forgetCalls box
  withProduct box args $ \t -> do
    menu t
    rowsOf t >>= (@?= [[C.pack (takeFileName p), "main", "ok"] | p <- sort expected])
    measured box expected
    check t
    send t "q"
    waitExit t >>= (@?= ExitSuccess)

optional :: Assertion
optional = withSandbox $ \box -> do
  a <- repoPath <$> newRepo box "one"
  b <- repoPath <$> newRepo box "two"
  let run names = dashboard box [] names (const (return ()))
      file = config box
      linked = home box </> "preferences"
  run [a,b]
  listDirectory (home box) >>= (@?= [])
  createDirectoryIfMissing True (takeDirectory file)
  forM_ ["", "[discovery]\n", "discovery.ignored_paths = []"] $ \bytes -> do
    B.writeFile file bytes
    run [a,b]
    B.readFile file >>= (@?= bytes)
    listDirectory (takeDirectory file) >>= (@?= ["config.toml"])
  removeFile file
  createSymbolicLink linked file
  let content = "discovery = { ignored_paths = [\"~/../work/one\"] }\n"
  B.writeFile linked content
  run [b]
  B.readFile linked >>= (@?= content)

branches :: Assertion
branches = withSandbox $ \box -> do
  let root = scanRoot box
      tags = takeDirectory (config box) </> "tags.shi"
  [deep, sibling, ordinary, literal] <- mapM (fmap repoPath . newRepo box)
    [".hidden/deep", "archives", "space", "patternX"]
  mapM_ (newRepo box) ["ryorin-runs/a", "temporary-worktree", "archive/sub", "space ", "pattern*"]
  createSymbolicLink root (home box </> "repos")
  settings box ["~/repos/ryorin-runs", "~/repos/temporary-worktree", root </> "archive",
                root </> "archive/sub", root </> "archive", root </> "space ", root </> "pattern*"]
  B.writeFile tags "outside/keep\n"
  let immediate = [sibling,ordinary,literal]
  dashboard box [] (deep:immediate) (const (return ()))
  dashboard box ["--no-recurse"] immediate (const (return ()))
  B.readFile tags >>= (@?= "outside/keep\n")

-- A pipe captures stdout separately from errors. These paths must exit
-- without displaying a dashboard, asking for input or starting even one Git.
runCLI :: Sandbox -> FilePath -> [String] -> IO (ExitCode, String, String)
runCLI box userHome args = do
  program <- productExecutable
  let environment = ("HOME",userHome) : filter ((/= "HOME") . fst) (productEnvironment box)
  requireSafeRepositories box environment (scanRoot box)
  forgetCalls box
  result <- readCreateProcessWithExitCode
    (fixtureProcess program args) { cwd = Just (scanRoot box), env = Just environment } ""
  recordedCalls box >>= (@?= [])
  return result

roots :: Assertion
roots = withSandbox $ \box -> do
  target <- repoPath <$> newRepo box "blocked"
  descendant <- repoPath <$> newRepo box "blocked/inner"
  other <- repoPath <$> newRepo box "other"
  let alias = sandboxRoot box </> "alias"
      jump = sandboxRoot box </> "jump"
      hostile = sandboxRoot box </> "control\ESC\n"
  createSymbolicLink target alias
  createSymbolicLink descendant jump
  createSymbolicLink descendant hostile
  forM_ [target, alias, jump </> ".."] $ \rule -> do
    settings box [rule]
    dashboard box [] [other] (const (return ()))
    forM_ [target, descendant, alias, jump </> "..", hostile] $ \path -> do
      requireInside box "root alias" path
      (code,out,err) <- runCLI box (home box) ["--path",path,"--no-recurse"]
      (code,err) @?= (ExitSuccess,"")
      assertBool out (isInfixOf "excluded" (map toLower out) && notElem "(Q)uit" (words out))
      when (path == hostile) $ assertBool out (isInfixOf "control\\x1b\\n" out && notElem '\ESC' out)

-- Use the OS as the oracle. On a distinguishing volume create both
-- directories, so lowercasing or Unicode normalization would prune too much.
spellings :: FilePath -> FilePath -> Assertion
spellings first second = withSandbox $ \box -> do
  let actual = scanRoot box </> first
      alternate = scanRoot box </> second
  visible <- repoPath <$> newRepo box "visible"
  void (newRepo box (first </> "inside"))
  found <- tryIOError (getFileStatus alternate)
  case found of
    Right s -> do
      original <- getFileStatus actual
      (deviceID s,fileID s) @?= (deviceID original,fileID original)
      settings box [alternate]
      dashboard box [] [visible] (const (return ()))
    Left e | isDoesNotExistError e -> do
      peer <- repoPath <$> newRepo box (second </> "peer")
      settings box [actual]
      dashboard box [] [visible,peer] (const (return ()))
    Left e -> ioError e

relaunch :: Assertion
relaunch = withSandbox $ \box -> do
  a <- repoPath <$> newRepo box "one"
  b <- repoPath <$> newRepo box "two"
  let future = scanRoot box </> "future/branch"
      monitor = sandboxRoot box </> "monitor"
      marker path = home box </> ("seen-" ++ takeFileName path)
      checked seen absent = do
        readFile (marker seen) >>= (@?= seen ++ "\n")
        doesPathExist (marker absent) >>= (@?= False)
        removeFile (marker seen)
  writeProgram monitor
    ["#!/bin/sh", "echo \"$PWD\" > \"$HOME/seen-${PWD##*/}\"", "printf 'token\\000/\\000'"]
  forM_ [a,b] $ \path -> do
    void (fixtureGit box path ["config", "core.fsmonitorHookVersion", "2"])
    void (fixtureGit box path ["config", "core.fsmonitor", monitor])
  settings box [b,future]
  dashboard box [] [a] $ \t -> do
    checked a b
    settings box [a,future]
    forgetCalls box
    send t "u" >> menu t
    measured box [a]
    checked a b
    forgetCalls box
    manualByMenu t "printf '%s\\n' \"$PWD\" >> \"$HOME/manual\""
    readFile (home box </> "manual") >>= (@?= a ++ "\n")
    measured box [a]
    checked a b
  void (newRepo box "future/branch/repo")
  dashboard box [] [b] (const (checked b a))

refused :: Sandbox -> FilePath -> IO String
refused box userHome = do
  (code,out,err) <- runCLI box userHome []
  (code,out) @?= (ExitFailure 1,"")
  assertBool (show err) (isInfixOf "config.toml" err && length (words err) > 1
    && all (\c -> not (isControl c) || c == '\n') err && not (isInfixOf "PRIVATE" err))
  return err

malformed :: Assertion
malformed = withSandbox $ \box -> do
  void (newRepo box "visible")
  void (newRepo box "first")
  settings box []
  let tags = takeDirectory (config box) </> "tags.shi"
      key = "[discovery]\nignored_paths = "
      bad = ["[discovery", "[other]", "[[discovery]]", "discovery = false",
             "[discovery]\nextra = []", "[discovery.nested]", key <> "[,]",
             key <> "[]\nignored_paths = []", key <> "[]\n[discovery]", "# \xff"]
         ++ map (key <>) ["'~/x'", "false", "{}", "0"]
         ++ [key <> "['~/../work/first', " <> item <> "]" |
              item <- ["false", "-1", "999999999999999999999999999999", "nan", "+inf", "-inf", "[]",
                       "''", "'relative'", "'~'", "'~user/x'", "\"~/nul\\u0000x\""]]
  B.writeFile tags "outside/preserve\n"
  forM_ bad $ \value -> do
    let bytes = value <> " # PRIVATE\n"
        context (HUnitFailure place why) = throwIO (HUnitFailure place (show value ++ "\n" ++ why))
    B.writeFile (config box) bytes
    void (handle context (refused box (home box)))
    B.readFile tags >>= (@?= "outside/preserve\n")
    B.readFile (config box) >>= (@?= bytes)

paths :: Assertion
paths = withSandbox $ \box -> do
  void (newRepo box "visible")
  let name = home box </> "entry"
      bad path = settings box [path] >> void (refused box (home box))
  bad (name </> "missing/../other")
  B.writeFile name "regular file"
  bad name
  bad (name </> "child")
  removeFile name
  createSymbolicLink "missing" name
  bad name
  bad (name </> "child")
  removeLink name
  createDirectoryIfMissing True (name </> "child")
  bracket_ (setFileMode name 0) (setFileMode name 0o700) $ do
    denied <- tryIOError (getFileStatus (name </> "child"))
    assertBool "expected a real permissions failure" (either isPermissionError (const False) denied)
    bad (name </> "child")

unsuitable :: Assertion
unsuitable = withSandbox $ \box -> do
  void (newRepo box "visible")
  let file = config box
      parent = takeDirectory file
      bad = void (refused box (home box))
  settings box []
  forM_ [(file,0o600),(parent,0o700)] $ \(path,mode) ->
    bracket_ (setFileMode path 0) (setFileMode path mode) $ do
      denied <- tryIOError (B.readFile file)
      assertBool "expected a real permissions failure" (either isPermissionError (const False) denied)
      bad
  removeFile file
  bracket_ (createDirectory file) (removeDirectory file) bad
  forM_ [createNamedPipe file 0o600, createSymbolicLink "missing" file, createSymbolicLink "config.toml" file] $ \make ->
    bracket_ make (removeLink file) bad
  removeDirectory parent
  bracket_ (B.writeFile parent "file") (removeFile parent) bad
  bracket_ (createSymbolicLink "missing" parent) (removeLink parent) bad

arguments :: Assertion
arguments = withSandbox $ \box -> do
  void (newRepo box "visible")
  let userHome = home box </> "unsafe\ESC\n"
      run = runCLI box userHome
  write userHome ".config/repoconductor/config.toml" "unknown = 'PRIVATE'\n"
  err <- refused box userHome
  assertBool (show err) (isInfixOf "unsafe\\x1b\\n" err)
  run ["--version"] >>= (@?= (ExitSuccess,"repoconductor 1.4.0\n",""))
  (code,out,said) <- run ["--help"]
  (code,said) @?= (ExitSuccess,"")
  assertBool out (isInfixOf "--path" out)
  forM_ [(["--ignore"],"--ignore"), (["--path","~/missing"],"literal")] $ \(args,why) -> do
    (exit,_,problem) <- run args
    exit @?= ExitFailure 1
    assertBool problem (isInfixOf why problem && not (isInfixOf "config.toml" problem))
