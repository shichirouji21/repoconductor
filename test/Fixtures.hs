{-# LANGUAGE OverloadedStrings #-}

-- | Repositories in the states the tests are about, and questions about them.
module Fixtures
  ( touch, diverged, committed, withSubmodule, moveSubmodule, mixed
  , holdingHook, letGo, hookStarted, hookEnded, hookGone, appeared
  , remoteReferences
  ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import qualified Data.Map.Strict as Map
import System.Directory
import System.FilePath ((</>))
import System.Posix.Files (setFileTimes)
import System.Posix.Signals (nullSignal, signalProcess)
import Publish.Model
import Publish.Parse (TreeChange(..), kindBetween, parseRawChanges)
import Sandbox
import Test.Tasty.HUnit

touch :: FilePath -> IO ()
touch path = setFileTimes path 1900000000 1900000000

-- | A repository whose branches main and other changed the same line of a, with both of other's commits unpublished.
diverged :: Sandbox -> [String] -> String -> IO FilePath
diverged sandbox format name = do
  repo <- newRepo sandbox name
  path <- case format of
    [] -> return (repoPath repo)
    _  -> do
      removePathForcibly (repoPath repo)
      _ <- fixtureGit sandbox (scanRoot sandbox) (["clone", "-q"] ++ format ++ [repoRemote repo, repoPath repo])
      return (repoPath repo)
  let git = fixtureGit sandbox path
  _ <- git ["checkout", "-q", "-b", "other"]
  write path "a" "theirs\n"
  commitAll sandbox path "theirs"
  write path "b" "theirs, too\n"
  commitAll sandbox path "second"
  _ <- git ["checkout", "-q", "main"]
  write path "a" "ours\n"
  commitAll sandbox path "ours"
  _ <- git ["push", "-q"]
  return path

-- | What a commit changed, read from its trees.
committed :: Sandbox -> FilePath -> IO [(Path, ChangeKind)]
committed sandbox path = do
  listing <- fixtureGit sandbox path
    ["diff-tree", "-r", "--raw", "-z", "--no-abbrev", "--no-renames", "--ignore-submodules=none", "HEAD~1", "HEAD"]
  case parseRawChanges listing of
    Left trouble -> assertFailure (C.unpack trouble)
    Right changes -> return (sort [(treePath c, kind) | c <- changes, Just kind <- [kindBetween (oldMode c) (newMode c)]])

withSubmodule :: Sandbox -> FilePath -> IO ()
withSubmodule sandbox path = do
  library <- newRepo sandbox "library"
  removePathForcibly (repoPath library)
  _ <- fixtureGit sandbox path ["submodule", "--quiet", "add", repoRemote library, "sub"]
  commitAll sandbox path "submodule"

moveSubmodule :: Sandbox -> FilePath -> IO ()
moveSubmodule sandbox path = do
  before <- B.readFile (path </> "sub" </> "a")
  write path "sub/a" (before <> "more\n")
  commitAll sandbox (path </> "sub") "new in the submodule"

-- | One file staged and changed again, one changed, one untracked, one ignored.
mixed :: Sandbox -> String -> IO Repo
mixed sandbox name = do
  repo <- newRepo sandbox name
  let path = repoPath repo
  write path ".gitignore" "ignored\n"
  commitAll sandbox path "ignore"
  _ <- fixtureGit sandbox path ["push", "-q"]
  write path "a" "staged\n"
  _ <- fixtureGit sandbox path ["add", "a"]
  write path "a" "staged and changed\n"
  write path "b" "changed\n"
  write path "new" "untracked\n"
  write path "ignored" "ignored\n"
  return repo

-- | A pre-commit hook that waits until 'letGo' and then ends with the given verdict.
--
-- It handles an interrupt by ending. Left to itself a shell goes on after Ctrl-C if the command it waits for happens to
-- end normally at that moment, and a test could not tell that from an interrupt that never reached the hook. Its process
-- id is written without starting a command, for the same reason.
holdingHook :: Sandbox -> FilePath -> String -> IO ()
holdingHook sandbox path verdict = do
  writeFile (sandboxRoot sandbox </> "hold-hook") ""
  writeHook (path </> ".git") "pre-commit"
    [ "trap 'exit 130' INT", "echo $$ > '" ++ record ++ "'"
    , "turns=0", "while [ -e '" ++ sandboxRoot sandbox </> "hold-hook" ++ "' ]; do"
    , "  turns=$((turns + 1)); [ $turns -lt 3000 ] || exit 97", "  sleep 0.02", "done"
    , "echo ended >> '" ++ path </> ".git" </> "hook-ended" ++ "'", verdict ]
  where record = path </> ".git" </> "hook-pid"

letGo :: Sandbox -> IO ()
letGo sandbox = removePathForcibly (sandboxRoot sandbox </> "hold-hook")

hookStarted, hookEnded :: FilePath -> IO ()
-- The hook has started when its process id is recorded to the end of the line, so that whoever waited can rely on it.
hookStarted path = eventually "the start of the hook" $ do
  there <- doesFileExist (path </> ".git" </> "hook-pid")
  record <- if there then B.readFile (path </> ".git" </> "hook-pid") else return ""
  return (if "\n" `B.isSuffixOf` record then Just () else Nothing)
hookEnded path = eventually "the end of the hook" $ appeared (path </> ".git" </> "hook-ended")

-- | Waits until the process of a 'holdingHook' does not exist any more.
hookGone :: FilePath -> IO ()
hookGone path = do
  pid <- read . C.unpack <$> B.readFile (path </> ".git" </> "hook-pid")
  eventually "the end of the hook's process" $ do
    alive <- try (signalProcess nullSignal (fromInteger pid)) :: IO (Either IOException ())
    return (either (const (Just ())) (const Nothing) alive)

appeared :: FilePath -> IO (Maybe ())
appeared path = (\there -> if there then Just () else Nothing) <$> doesFileExist path

remoteReferences :: Sandbox -> FilePath -> IO (Map.Map ByteString ByteString)
remoteReferences sandbox remote = do
  listing <- fixtureGit sandbox remote ["for-each-ref", "--format=%(refname) %(objectname)"]
  return (Map.fromList [(name, B.drop 1 commit) | entry <- C.lines listing, let (name, commit) = C.break (== ' ') entry])
