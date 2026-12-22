{-# LANGUAGE OverloadedStrings #-}

module SandboxTests (sandboxTests) where

import Control.Exception (try)
import Control.Monad (forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import System.Directory
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Posix.Files (createSymbolicLink, setFileMode, setFileTimes)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process
import Candidate
import Publish.Decide
import Publish.Git hiding (git)
import qualified Publish.Git as Git
import Publish.Model
import Publish.Parse (parseRawChanges, TreeChange(..), kindBetween)
import Sandbox
import Terminal
import Test.Tasty hiding (after)
import Test.Tasty.HUnit

sandboxTests :: TestTree
sandboxTests = testGroup "sandbox"
  [ harnessTests, writeFreeTests, operationTests, placeTests, upstreamTests, contentTests, nameTests
  , untrackedCommitTests, pushTests ]

-- ---------------------------------------------------------------------------
-- What the product observes and decides

productGit :: Sandbox -> [(String, String)] -> IO Git
productGit sandbox more =
  openGitIn (sandboxRoot sandbox </> "bin" </> "git") (productEnvironment sandbox ++ more) >>= either (assertFailure . C.unpack) return

decideFor :: Sandbox -> Inclusion -> FilePath -> IO Decision
decideFor sandbox = decideWith sandbox []

decideWith :: Sandbox -> [(String, String)] -> Inclusion -> FilePath -> IO Decision
decideWith sandbox more inclusion directory = do
  requireSafeRepositories sandbox (productEnvironment sandbox) directory
  how <- productGit sandbox more
  decide inclusion <$> observe how directory

-- | Decides in both modes and checks that this changed nothing at all, the Git directory included, and that every
-- recorded call is a known query.
decideUntouched :: Sandbox -> FilePath -> IO (Decision, Decision)
decideUntouched sandbox directory = do
  forgetCalls sandbox
  before <- snapshotWithGitDirectory sandbox directory
  requireSafeRepositories sandbox (productEnvironment sandbox) directory
  how <- productGit sandbox []
  facts <- observe how directory          -- the same for both modes
  after <- snapshotWithGitDirectory sandbox directory
  assertUnchanged "the repository" before after
  calls <- recordedCalls sandbox
  assertBool "no call was recorded" (not (null calls))
  writingCalls calls @?= []
  return (decide TrackedOnly facts, decide WithUntracked facts)

expectBoth :: Sandbox -> FilePath -> Decision -> Assertion
expectBoth sandbox directory expected = do
  (tracked, untracked) <- decideUntouched sandbox directory
  tracked @?= expected
  untracked @?= expected

planFor :: Sandbox -> Inclusion -> FilePath -> IO Plan
planFor sandbox inclusion directory = decideFor sandbox inclusion directory >>= planOf

planOf :: Decision -> IO Plan
planOf (Publish plan) = return plan
planOf other          = assertFailure ("expected a plan, got " ++ show other)

touch :: FilePath -> IO ()
touch path = setFileTimes path 1900000000 1900000000

-- ---------------------------------------------------------------------------

harnessTests :: TestTree
harnessTests = testGroup "harness"
  [ testCase "stops at a path outside the sandbox, a link that leads out included" $ withSandbox $ \sandbox -> do
      outside <- canonicalizePath "/usr"
      stopsAt (requireInside sandbox "a directory" outside)
      createSymbolicLink outside (scanRoot sandbox </> "way-out")
      stopsAt (requireInside sandbox "a directory" (scanRoot sandbox </> "way-out"))
      stopsAt (fixtureGit sandbox outside ["status"])
      requireInside sandbox "a directory" (scanRoot sandbox)
  , testCase "stops when the sandbox itself is not a new temporary directory" $ withSandbox $ \sandbox ->
      stopsAt (requireInside sandbox { sandboxRoot = "/usr" } "a directory" "/usr/bin")
  , testCase "stops at a home, a repository or a remote outside the sandbox" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let check = requireSafeRepositories sandbox
          environment = productEnvironment sandbox
          git = fixtureGit sandbox (repoPath repo)
      check environment (scanRoot sandbox)
      stopsAt (check [("HOME", "/usr")] (scanRoot sandbox))
      stopsAt (check [] (scanRoot sandbox))
      stopsAt (check environment "/usr")
      forM_ [ ["remote.origin.pushurl", "/usr/elsewhere.git"], ["remote.other.url", "https://host.invalid/x.git"]
            , ["remote.other.url", "file:///usr/x.git"], ["url./usr/.insteadOf", "short:"], ["core.worktree", "/usr"] ] $ \setting -> do
        _ <- git ("config" : setting)
        stopsAt (check environment (scanRoot sandbox))
        _ <- git ["config", "--unset", head' setting]
        check environment (scanRoot sandbox)
  , testCase "a snapshot sees every kind of change" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git = fixtureGit sandbox path
      write path ".gitignore" "ignored\n"
      commitAll sandbox path "ignore"
      forM_ [ ("the index", write path "a" "2\n" >> git ["add", "a"] >> write path "a" "one\n")
            , ("an untracked file", write path "new" "x")
            , ("an ignored file", write path "ignored" "x")
            , ("a mode", setFileMode (path </> "b") 0o755)
            , ("a commit", git ["commit", "-q", "--allow-empty", "-m", "x"] >> return ())
            , ("a reference", git ["branch", "other"] >> return ())
            , ("the configuration", git ["config", "x.y", "z"] >> return ())
            , ("the remote", git ["push", "-q", "origin", "HEAD:refs/heads/more"] >> git ["update-ref", "-d", "refs/remotes/origin/more"] >> return ())
            ] $ \(what, change) -> do
        before <- snapshot sandbox path
        _ <- change
        after <- snapshot sandbox path
        when (before == after) $ assertFailure ("a change of " ++ what ++ " is not seen")
  , testCase "the record tells queries from writing commands, and a held command waits" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      how <- productGit sandbox []
      forgetCalls sandbox
      _ <- Git.git how (repoPath repo) ["rev-parse", "HEAD"]
      (writingCalls <$> recordedCalls sandbox) >>= (@?= [])
      forM_ [["status"], ["add", "."], ["diff", "HEAD"], ["hash-object", "-w", "a"], ["config", "x.y", "z"]] $ \command -> do
        forgetCalls sandbox
        _ <- Git.git how (repoPath repo) command
        (map callArguments . writingCalls <$> recordedCalls sandbox) >>= (@?= [command])
      holdCommand sandbox "commit"
      environment <- return (productEnvironment sandbox)
      (_, _, _, process) <- createProcess (proc (sandboxRoot sandbox </> "bin" </> "git") ["commit", "--allow-empty", "-m", "x"])
        { cwd = Just (repoPath repo), env = Just environment, std_out = NoStream, std_err = NoStream }
      where' <- waitHeld sandbox "commit" 1
      where' @?= [repoPath repo]
      getProcessExitCode process >>= (@?= Nothing)
      releaseCommand sandbox "commit"
      waitForProcess process >>= (@?= ExitSuccess)
  ]
  where
    head' = foldr const ""
    stopsAt action = do
      result <- try action
      case result of
        Left (OutsideSandbox _) -> return ()
        Right _                 -> assertFailure "the harness went on"

-- | Nothing may be written while the user has not answered, not even a refreshed index file.
writeFreeTests :: TestTree
writeFreeTests = testCase "observing writes nothing, starts no index hook and reports no untouched file" $ withSandbox $ \sandbox -> do
  repo <- newRepo sandbox "repo"
  let path = repoPath repo
  write path "binary" "x\0y"
  write path "attribute" "text\n"
  write path ".gitattributes" "attribute -diff\n"
  commitAll sandbox path "more"
  _ <- fixtureGit sandbox path ["push", "-q"]
  writeHook (path </> ".git") "post-index-change" []
  forM_ ["a", "binary", "attribute"] (touch . (path </>))
  expectBoth sandbox path (NothingToDo 0 [])
  write path "b" "two\n"
  (tracked, _) <- decideUntouched sandbox path
  plan <- planOf tracked
  planChanges plan @?= [Change "b" Modified InIndex]
  ran <- doesFileExist (path </> ".git" </> "hook-ran")
  ran @?= False
  _ <- fixtureGit sandbox path ["status"]
  control <- doesFileExist (path </> ".git" </> "hook-ran")
  assertBool "the hook does not even run for a plain git status" control

-- ---------------------------------------------------------------------------
-- Unfinished operations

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

operationTests :: TestTree
operationTests = testGroup "unfinished operations are refused before and after the conflicts are resolved" $
  [ testGroup label
      [ conflicting "merge" format ["merge", "other"] [InProgress Merge "MERGE_HEAD"] ["merge", "--abort"]
      , conflicting "cherry-pick" format ["cherry-pick", "other~1"] [InProgress CherryPick "CHERRY_PICK_HEAD"] ["cherry-pick", "--abort"]
      , conflicting "cherry-pick of two" format ["cherry-pick", "other~2..other"]
          [InProgress CherryPick "CHERRY_PICK_HEAD", InProgress Sequence "sequencer"] ["cherry-pick", "--abort"]
      , conflicting "revert" format ["revert", "--no-edit", "HEAD~1"] [InProgress Revert "REVERT_HEAD"] ["revert", "--abort"]
      , conflicting "rebase" format ["rebase", "other"] [InProgress Rebase "rebase-merge"] ["rebase", "--abort"]
      , conflicting "rebase --apply" format ["rebase", "--apply", "other"] [InProgress Rebase "rebase-apply"] ["rebase", "--abort"]
      ]
  | (label, format) <- [("files", []), ("reftable", ["--ref-format=reftable"])] ]
  ++
  [ testCase "a cherry-pick of two whose first was committed by hand" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      fixtureGitFails sandbox path ["cherry-pick", "other~2..other"]
      write path "a" "resolved\n"
      commitAll sandbox path "by hand"
      expectBoth sandbox path (Refused [Unfinished (InProgress Sequence "sequencer")])
      thenPublishes sandbox path ["cherry-pick", "--quit"]
  , testCase "git am" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      patch <- fixtureGit sandbox path ["format-patch", "-1", "other~1", "--stdout"]
      write (sandboxRoot sandbox) "patch" patch
      fixtureGitFails sandbox path ["am", sandboxRoot sandbox </> "patch"]
      expectBoth sandbox path (Refused [Unfinished (InProgress ApplyPatches "rebase-apply")])
      thenPublishes sandbox path ["am", "--abort"]
  , testCase "a merge without conflict that waits for its commit" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      _ <- fixtureGit sandbox path ["checkout", "-q", "-b", "other"]
      write path "c" "new\n"
      commitAll sandbox path "other"
      _ <- fixtureGit sandbox path ["checkout", "-q", "main"]
      _ <- fixtureGit sandbox path ["merge", "-q", "--no-commit", "--no-ff", "other"]
      expectBoth sandbox path (Refused [Unfinished (InProgress Merge "MERGE_HEAD")])
      thenPublishes sandbox path ["merge", "--abort"]
  , testCase "bisect, while HEAD is still on the branch" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      _ <- fixtureGit sandbox path ["bisect", "start"]
      expectBoth sandbox path (Refused [Unfinished (InProgress Bisect "BISECT_LOG")])
      thenPublishes sandbox path ["bisect", "reset"]
  ]
  ++
  [ testCase ("a " ++ command ++ " in a linked worktree, and none next to it") $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      let linked = scanRoot sandbox </> "linked"
      _ <- fixtureGit sandbox path ["worktree", "add", "-q", "-b", "side", linked, "main"]
      _ <- fixtureGit sandbox linked ["push", "-q", "-u", "origin", "side"]
      fixtureGitFails sandbox linked [command, "other"]
      expectBoth sandbox linked (Refused [Unmerged ["a"], Unfinished found])
      expectBoth sandbox path (NothingToDo 0 [])
      thenPublishes sandbox linked [command, "--abort"]
  | (command, found) <- [("merge", InProgress Merge "MERGE_HEAD"), ("rebase", InProgress Rebase "rebase-merge")] ]
  ++
  [ testCase "a marker that Git cannot resolve or nobody can read" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      write (path </> ".git") "MERGE_HEAD" ""
      expectBoth sandbox path (Refused [Unfinished (InProgress Merge "MERGE_HEAD")])
      removeFile (path </> ".git" </> "MERGE_HEAD")
      createDirectory (path </> ".git" </> "sequencer")
      setFileMode (path </> ".git" </> "sequencer") 0
      expectBoth sandbox path (Refused [Unfinished (InProgress Sequence "sequencer")])
      setFileMode (path </> ".git" </> "sequencer") 0o755
      removeDirectory (path </> ".git" </> "sequencer")
      thenPublishes sandbox path ["status"]
  , testCase "a branch named like a marker is none" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      _ <- fixtureGit sandbox path ["update-ref", "refs/heads/MERGE_HEAD", "HEAD"]
      _ <- fixtureGit sandbox path ["update-ref", "refs/heads/CHERRY_PICK_HEAD", "HEAD"]
      expectBoth sandbox path (NothingToDo 0 [])
      thenPublishes sandbox path ["status"]
  , testCase "a stash pop is refused while unmerged and is an ordinary change once resolved" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      write path "a" "stashed\n"
      _ <- fixtureGit sandbox path ["stash", "-q"]
      write path "a" "committed\n"
      commitAll sandbox path "between"
      fixtureGitFails sandbox path ["stash", "pop"]
      expectBoth sandbox path (Refused [Unmerged ["a"]])
      write path "a" "resolved\n"
      _ <- fixtureGit sandbox path ["add", "a"]
      plan <- planFor sandbox TrackedOnly path
      planChanges plan @?= [Change "a" Modified InIndex]
  ]
  where
    conflicting name format command found abort = testCase name $ withSandbox $ \sandbox -> do
      path <- diverged sandbox format "repo"
      if "revert" `elem` command
        then do
          write path "a" "ours again\n"
          commitAll sandbox path "again"
          _ <- fixtureGit sandbox path ["push", "-q"]
          return ()
        else return ()
      fixtureGitFails sandbox path command
      expectBoth sandbox path (Refused (Unmerged ["a"] : map Unfinished found))
      write path "a" "resolved\n"
      _ <- fixtureGit sandbox path ["add", "a"]
      expectBoth sandbox path (Refused (map Unfinished found))
      thenPublishes sandbox path abort

    -- The same fixture without the state in question: so it was the state that was refused.
    thenPublishes sandbox path command = do
      _ <- fixtureGit sandbox path command
      write path "b" "changed\n"
      plan <- planFor sandbox TrackedOnly path
      planChanges plan @?= [Change "b" Modified InIndex]

-- ---------------------------------------------------------------------------
-- Which repository

placeTests :: TestTree
placeTests = testGroup "exact target"
  [ testCase "a directory whose .git is no repository, inside another repository" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "outer"
      let inner = repoPath repo </> "inner"
      createDirectoryIfMissing True (inner </> ".git")
      write inner "file" "x"
      (tracked, _) <- decideUntouched sandbox inner
      tracked @?= Refused [NotItsOwnRepository (C.pack (repoPath repo))]
  , testCase "a directory whose .git is no repository at all" $ withSandbox $ \sandbox -> do
      let lone = scanRoot sandbox </> "lone"
      createDirectoryIfMissing True (lone </> ".git")
      decision <- decideFor sandbox TrackedOnly lone
      case decision of
        Refused [Unreadable reason] -> assertBool (show reason) ("not a git repository" `B.isInfixOf` reason)
        other -> assertFailure (show other)
  , testCase "variables that select a repository do not reach Git, those that configure it do" $ withSandbox $ \sandbox -> do
      shown <- newRepo sandbox "shown"
      other <- newRepo sandbox "other"
      write (repoPath shown) "a" "two\n"
      write (repoPath other) "b" "two\n"
      let selecting = [ ("GIT_DIR", repoPath other </> ".git"), ("GIT_WORK_TREE", repoPath other)
                      , ("GIT_INDEX_FILE", repoPath other </> ".git" </> "index") ]
          configuring = [("GIT_CONFIG_COUNT", "1"), ("GIT_CONFIG_KEY_0", "remote.origin.mirror"), ("GIT_CONFIG_VALUE_0", "true")]
      plan <- planOf =<< decideWith sandbox selecting TrackedOnly (repoPath shown)
      planChanges plan @?= [Change "a" Modified InIndex]
      planPushAddresses plan @?= [C.pack (repoRemote shown)]
      decideWith sandbox configuring TrackedOnly (repoPath shown) >>= (@?= Skipped (RemoteIsMirror "origin"))
  , testCase "two worktrees of one repository are two targets" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let linked = scanRoot sandbox </> "linked"
          git' = fixtureGit sandbox
      _ <- git' (repoPath repo) ["worktree", "add", "-q", "-b", "side", linked, "main"]
      _ <- git' linked ["push", "-q", "-u", "origin", "side"]
      write (repoPath repo) "a" "two\n"
      write linked "b" "two\n"
      one <- planFor sandbox TrackedOnly (repoPath repo)
      other <- planFor sandbox TrackedOnly linked
      (planBranch one, planChanges one) @?= ("refs/heads/main", [Change "a" Modified InIndex])
      (planBranch other, planChanges other) @?= ("refs/heads/side", [Change "b" Modified InIndex])
  , testCase "a path that leads through a symbolic link" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "a" "two\n"
      createSymbolicLink (scanRoot sandbox) (sandboxRoot sandbox </> "link")
      plan <- planFor sandbox TrackedOnly (sandboxRoot sandbox </> "link" </> "repo")
      planChanges plan @?= [Change "a" Modified InIndex]
  ]

-- ---------------------------------------------------------------------------
-- Branch, upstream and push destination

upstreamTests :: TestTree
upstreamTests = testGroup "branch and upstream"
  [ decided "a detached HEAD" (\git _ -> git ["checkout", "-q", "--detach"]) (Skipped HeadIsDetached)
  , testCase "a branch called (detached) is a branch" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      _ <- fixtureGit sandbox (repoPath repo) ["checkout", "-q", "-b", "(detached)"]
      _ <- fixtureGit sandbox (repoPath repo) ["push", "-q", "-u", "origin", "(detached)"]
      expectBoth sandbox (repoPath repo) (NothingToDo 0 [])
  , testCase "a repository without a commit" $ withSandbox $ \sandbox -> do
      let path = scanRoot sandbox </> "fresh"
      createDirectory path
      _ <- fixtureGit sandbox path ["init", "-q"]
      write path "a" "x"
      expectBoth sandbox path (Skipped NoCommitYet)
  , testCase "a repository without a remote" $ withSandbox $ \sandbox -> do
      let path = scanRoot sandbox </> "local"
      createDirectory path
      _ <- fixtureGit sandbox path ["init", "-q"]
      write path "a" "x"
      commitAll sandbox path "first"
      expectBoth sandbox path (Skipped HasNoUpstream)
  , decided "a new branch" (\git _ -> git ["checkout", "-q", "-b", "new"]) (Skipped HasNoUpstream)
  , decided "a local upstream" (\git _ -> git ["checkout", "-q", "-b", "new", "--track", "main"]) (Skipped (UpstreamIsLocal "refs/heads/main"))
  , decided "an upstream that is gone" (\git _ -> git ["update-ref", "-d", "refs/remotes/origin/main"])
      (Skipped (UpstreamIsGone "refs/remotes/origin/main"))
  , decided "a pushRemote without a branch there" (\git _ -> git ["config", "branch.main.pushRemote", "fork"])
      (Skipped (PushGoesElsewhere "refs/remotes/origin/main" ""))
  , decided "a branch whose upstream has another name" (\git _ -> git ["branch", "-m", "renamed"])
      (Skipped (PushGoesElsewhere "refs/remotes/origin/main" ""))
  , decided "push.default=current for such a branch"
      (\git _ -> git ["push", "-q", "origin", "main:renamed"] >> git ["branch", "-m", "renamed"] >> git ["config", "push.default", "current"])
      (Skipped (PushGoesElsewhere "refs/remotes/origin/main" "refs/remotes/origin/renamed"))
  , decided "push.default=nothing" (\git _ -> git ["config", "push.default", "nothing"])
      (Skipped (PushGoesElsewhere "refs/remotes/origin/main" ""))
  , decided "a mirror" (\git _ -> git ["config", "remote.origin.mirror", "true"]) (Skipped (RemoteIsMirror "origin"))
  , decided "a branch that is behind" (\git _ -> git ["reset", "-q", "--soft", "HEAD~1"]) (Skipped (IsBehind 1))
  , testCase "push.default=upstream makes another name publishable" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      _ <- fixtureGit sandbox (repoPath repo) ["branch", "-m", "renamed"]
      _ <- fixtureGit sandbox (repoPath repo) ["config", "push.default", "upstream"]
      write (repoPath repo) "a" "two\n"
      plan <- planFor sandbox TrackedOnly (repoPath repo)
      (planBranch plan, planRemoteBranch plan) @?= ("refs/heads/renamed", "refs/heads/main")
  , testCase "every address the push goes to is read from Git" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      one <- bareRemote sandbox "one"
      two <- bareRemote sandbox "two"
      let git = fixtureGit sandbox (repoPath repo)
          addresses = do
            write (repoPath repo) "a" "two\n"
            plan <- planFor sandbox TrackedOnly (repoPath repo)
            return (planFetchAddress plan, planPushAddresses plan)
          fetch = C.pack (repoRemote repo)
      addresses >>= (@?= (fetch, [fetch]))
      _ <- git ["config", "remote.origin.pushurl", one]
      addresses >>= (@?= (fetch, [C.pack one]))
      _ <- git ["config", "--add", "remote.origin.pushurl", two]
      addresses >>= (@?= (fetch, [C.pack one, C.pack two]))
      _ <- git ["config", "--unset-all", "remote.origin.pushurl"]
      _ <- git ["config", "url." ++ two ++ ".pushInsteadOf", repoRemote repo]
      addresses >>= (@?= (fetch, [C.pack two]))
  , testCase "a remote whose addresses cannot be read refuses only where they are needed" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let failing = sandboxRoot sandbox </> "bin" </> "git-without-addresses"
          decision = do
            how <- openGitIn failing (productEnvironment sandbox) >>= either (assertFailure . C.unpack) return
            decide TrackedOnly <$> observe how (repoPath repo)
      writeFile failing (unlines
        [ "#!/bin/sh", "case \"$*\" in *get-url*) echo 'no address today' >&2; exit 3;; esac"
        , "exec '" ++ sandboxRoot sandbox </> "bin" </> "git" ++ "' \"$@\"" ])
      setFileMode failing 0o755
      decision >>= (@?= Refused [Unreadable "no address today"])
      _ <- fixtureGit sandbox (repoPath repo) ["checkout", "-q", "-b", "without-upstream"]
      decision >>= (@?= Skipped HasNoUpstream)
  ]
  where
    -- Two published commits; after the check the state is undone by a fresh clone, which must be publishable.
    decided name change expected = testCase name $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let git = fixtureGit sandbox (repoPath repo)
      write (repoPath repo) "b" "two\n"
      commitAll sandbox (repoPath repo) "second"
      _ <- git ["push", "-q"]
      _ <- change git repo
      write (repoPath repo) "a" "dirty\n"
      expectBoth sandbox (repoPath repo) expected
      clean <- cloneOf sandbox (repoRemote repo) (scanRoot sandbox </> "clean")
      write clean "a" "dirty\n"
      plan <- planFor sandbox TrackedOnly clean
      planChanges plan @?= [Change "a" Modified InIndex]

-- ---------------------------------------------------------------------------
-- Plan and commit agree

-- | What a commit changed, read from its trees.
committed :: Sandbox -> FilePath -> IO [(Path, ChangeKind)]
committed sandbox path = do
  listing <- fixtureGit sandbox path
    ["diff-tree", "-r", "--raw", "-z", "--no-abbrev", "--no-renames", "--ignore-submodules=none", "HEAD~1", "HEAD"]
  case parseRawChanges listing of
    Left trouble -> assertFailure (C.unpack trouble)
    Right changes -> return (sort [(treePath c, kind) | c <- changes, Just kind <- [kindBetween (oldMode c) (newMode c)]])

contentTests :: TestTree
contentTests = testGroup "the plan names exactly what git commit -a commits"
  [ agree "ordinary changes, staged or not" (\sandbox path -> do
      write path "a" "staged\n" >> add sandbox path "a" >> write path "b" "unstaged\n"
      write path "new" "x" >> add sandbox path "new") [("a", Modified), ("b", Modified), ("new", Added)]
  , agree "an intent-to-add entry" (\sandbox path -> write path "new" "x" >> git' sandbox path ["add", "-N", "new"]) [("new", Added)]
  , agree "an intent-to-add entry whose file is gone" (\sandbox path ->
      write path "new" "x" >> git' sandbox path ["add", "-N", "new"] >> removeFile (path </> "new")) []
  , agree "staged, then set back" (\sandbox path ->
      write path "a" "two\n" >> add sandbox path "a" >> write path "a" "one\n") []
  , agree "staged as new, then deleted" (\sandbox path ->
      write path "new" "x" >> add sandbox path "new" >> removeFile (path </> "new")) []
  , agree "a binary file staged, then set back, next to one really changed" (\sandbox path -> do
      write path "bin" "x\0y" >> write path "bin2" "x\0y" >> commitAll sandbox path "binary"
      write path "bin" "x\0z" >> add sandbox path "bin" >> write path "bin" "x\0y" >> write path "bin2" "x\0z")
      [("bin2", Modified)]
  , agree "the same with a name that needs quoting" (\sandbox path -> do
      write path "q\"b\n\233" "x\0y" >> commitAll sandbox path "binary"
      write path "q\"b\n\233" "x\0z" >> git' sandbox path ["add", "-A"] >> write path "q\"b\n\233" "x\0y") []
  , agree "line endings that Git normalises away" (\sandbox path ->
      git' sandbox path ["config", "core.autocrlf", "input"] >> write path "a" "one\r\n") []
  , agree "a type change and a mode change" (\_ path ->
      removeFile (path </> "a") >> createSymbolicLink "b" (path </> "a") >> setFileMode (path </> "b") 0o755)
      [("a", TypeChanged), ("b", Modified)]
  , agree "a mode staged, then set back" (\sandbox path ->
      setFileMode (path </> "a") 0o755 >> add sandbox path "a" >> setFileMode (path </> "a") 0o644) []
  , agree "removed from the index and kept on disk" (\sandbox path -> git' sandbox path ["rm", "-q", "--cached", "a"]) [("a", Deleted)]
  , agree "a staged rename and a staged copy, whatever the display settings" (\sandbox path -> do
      forM_ ["status.renames", "diff.renames"] $ \key -> git' sandbox path ["config", key, "copies"]
      git' sandbox path ["config", "status.showUntrackedFiles", "no"]
      git' sandbox path ["mv", "a", "moved"]
      write path "copy" "one\n" >> write path "b" "one\nmore\n" >> git' sandbox path ["add", "copy", "b"])
      [("a", Deleted), ("b", Modified), ("copy", Added), ("moved", Added)]
  , agree "a file replaced by a directory" (\_ path -> removeFile (path </> "a") >> write path "a/x" "x") [("a", Deleted)]
  , agree "a tracked file that matches .gitignore" (\sandbox path ->
      write path ".gitignore" "a\n" >> commitAll sandbox path "ignore" >> write path "a" "two\n") [("a", Modified)]
  , agree "a submodule with changes inside only" (\sandbox path ->
      withSubmodule sandbox path >> write path "sub/a" "inside\n") []
  , agree "a submodule with a new commit" (\sandbox path ->
      withSubmodule sandbox path >> moveSubmodule sandbox path) [("sub", Modified)]
  , agree "ignore=all in the repository's configuration does not hide it" (\sandbox path -> do
      withSubmodule sandbox path >> git' sandbox path ["config", "submodule.sub.ignore", "all"]
      moveSubmodule sandbox path) [("sub", Modified)]
  , agree "ignore=all in .gitmodules does" (\sandbox path -> do
      withSubmodule sandbox path >> git' sandbox path ["config", "-f", ".gitmodules", "submodule.sub.ignore", "all"]
      commitAll sandbox path "ignore" >> moveSubmodule sandbox path) []
  , agree "diff.ignoreSubmodules=all does" (\sandbox path -> do
      withSubmodule sandbox path >> git' sandbox path ["config", "diff.ignoreSubmodules", "all"]
      moveSubmodule sandbox path) []
  , agree "an ignored submodule that was staged by force" (\sandbox path -> do
      withSubmodule sandbox path >> git' sandbox path ["config", "-f", ".gitmodules", "submodule.sub.ignore", "all"]
      commitAll sandbox path "ignore" >> moveSubmodule sandbox path
      git' sandbox path ["add", "-f", "sub"] >> moveSubmodule sandbox path) [("sub", Modified)]
  ]
  where
    git' sandbox path arguments = () <$ fixtureGit sandbox path arguments
    add sandbox path name = git' sandbox path ["add", name]

    agree name change expected = testCase name $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      write path "touched" "same\n"
      commitAll sandbox path "touched"
      () <- change sandbox path
      _ <- fixtureGit sandbox path ["push", "-q"]
      touch (path </> "touched")
      (decision, _) <- decideUntouched sandbox path
      let planned = case decision of
            Publish plan    -> [(changePath c, changeKind c) | c <- planChanges plan]
            NothingToDo _ _ -> []
            other           -> [(C.pack (show other), Modified)]
      planned @?= expected
      if null expected
        then fixtureGitFails sandbox path ["commit", "-q", "-a", "-m", "all"]
        else do
          git' sandbox path ["commit", "-q", "-a", "-m", "all"]
          committed sandbox path >>= (@?= expected)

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

-- ---------------------------------------------------------------------------
-- Names

oddNames :: [ByteString]
oddNames = sort
  [ " leading", "*.txt", "-dash", ":(top)x/f", "[a].txt", "line\nbreak", "q\"uo'te", "tab\there", "back\\slash", "caf\xc3\xa9"
  , "deep/er/file", "plain.txt" ]

nameTests :: TestTree
nameTests = testGroup "names are exact from Git to the plan and back" $
  [ testCase ("only the named files are added, with " ++ label) $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      forM_ oddNames $ \name -> writeRaw path name "x"
      plan <- planOf =<< decideWith sandbox more WithUntracked path
      planChanges plan @?= [Change name Added FromUntracked | name <- oddNames]
      writeRaw path "x.txt" "appeared later"
      how <- productGit sandbox more
      ending <- commitPlanned how path "odd" plan
      case ending of
        Committed _ -> return ()
        other       -> assertFailure (show other)
      committed sandbox path >>= (@?= [(name, Added) | name <- oddNames])
  | (label, more) <- [ ("no variable set", []), ("GIT_LITERAL_PATHSPECS", [("GIT_LITERAL_PATHSPECS", "1")])
                     , ("GIT_GLOB_PATHSPECS", [("GIT_GLOB_PATHSPECS", "1")]) ] ]
  ++
  [ testCase "a name that is not UTF-8" $ withSandbox $ \sandbox -> do
      -- Such a file cannot exist on every file system, but an index can name one that is gone from disk.
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      object <- fixtureGitInput sandbox path ["hash-object", "-w", "--stdin"] "x"
      _ <- fixtureGitInput sandbox path ["update-index", "--index-info"] ("100644 " <> object <> "\tb\xff\x64\n")
      tree <- fixtureGit sandbox path ["write-tree"]
      commit <- fixtureGit sandbox path ["commit-tree", "-p", "HEAD", "-m", "odd", C.unpack tree]
      _ <- fixtureGit sandbox path ["update-ref", "HEAD", C.unpack commit]
      plan <- planFor sandbox TrackedOnly path
      planChanges plan @?= [Change "b\xff\x64" Deleted InIndex]
  , testCase "in a locale without UTF-8 directory, branch and file names stay exact, too" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "r\233 po"
      let path = repoPath repo
          branch = "br\228nch"
      _ <- fixtureGit sandbox path ["checkout", "-q", "-b", branch]
      _ <- fixtureGit sandbox path ["push", "-q", "-u", "origin", branch]
      writeRaw path "caf\xc3\xa9" "x"
      self <- getExecutablePath
      -- A process of its own, because a program's locale is that of its environment: LC_ALL=C here.
      (code, _, err) <- readCreateProcessWithExitCode (proc self ["--commit-host", path])
        { cwd = Just (sandboxRoot sandbox), env = Just (productEnvironment sandbox) } ""
      (code, err) @?= (ExitSuccess, "")
      committed sandbox path >>= (@?= [("caf\xc3\xa9", Added)])
      plan <- planFor sandbox TrackedOnly path
      (planBranch plan, planExisting plan) @?= ("refs/heads/br\xc3\xa4nch", 1)
  , testCase "more names than fit on a command line" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          names = sort [C.pack ("many/" ++ replicate 200 'n' ++ show n) | n <- [1 .. 6000 :: Int]]
      createDirectory (path </> "many")
      forM_ names $ \name -> B.writeFile (path </> C.unpack name) ""
      assertBool "too few names to prove anything" (sum (map B.length names) > 1100000)
      plan <- planFor sandbox WithUntracked path
      map changePath (planChanges plan) @?= names
      how <- productGit sandbox []
      _ <- commitPlanned how path "many" plan
      map fst <$> committed sandbox path >>= (@?= names)
  , testCase "a named file that becomes a directory is not followed into it" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      write path "one" "x"
      write path "two" "x"
      plan <- planFor sandbox WithUntracked path
      removeFile (path </> "two")
      write path "two/inside" "x"
      before <- snapshot sandbox path
      how <- productGit sandbox []
      ending <- commitPlanned how path "x" plan
      case ending of
        NotPrepared _ -> return ()
        other         -> assertFailure (show other)
      snapshot sandbox path >>= assertUnchanged "the repository" before
  ]
  where
    -- The tests' own file names are bytes; the file system calls take strings in the locale's encoding.
    writeRaw directory name content = do
      let script = "mkdir -p \"$(dirname -- \"$1\")\" && printf %s \"$2\" > \"$1\""
      (_, _, _, process) <- createProcess (proc "/bin/sh" ["-c", script, "sh", "./" ++ decodeLocal name, content]) { cwd = Just directory }
      code <- waitForProcess process
      unless (code == ExitSuccess) $ assertFailure ("fixture: cannot write " ++ show name)
    decodeLocal = T.unpack . T.decodeUtf8

-- ---------------------------------------------------------------------------
-- Committing with untracked files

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

untrackedCommitTests :: TestTree
untrackedCommitTests = testGroup "a commit with untracked files" $
  [ testCase ("a rejecting " ++ hook ++ " hook leaves the split and the untracked files as they were") $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      writeHook (path </> ".git") hook ["echo no >&2", "exit 1"]
      forM_ [TrackedOnly, WithUntracked] $ \inclusion -> do
        plan <- planFor sandbox inclusion path
        before <- snapshot sandbox path
        how <- productGit sandbox []
        ending <- commitPlanned how path "x" plan
        ending @?= NotCommitted "no" (Right ())
        snapshot sandbox path >>= assertUnchanged "the repository" before
      ran <- B.readFile (path </> ".git" </> "hook-ran")
      length (C.lines ran) @?= 2
  | hook <- ["pre-commit", "commit-msg"] ]
  ++
  [ testCase "a symbolic link is added as a link, nested repositories and blocked names are left out" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      write path "d/x" "x"
      commitAll sandbox path "directory"
      createSymbolicLink "nowhere" (path </> "link")
      createDirectory (path </> "nest")
      _ <- fixtureGit sandbox (path </> "nest") ["init", "-q"]
      write path "nest/file" "x"
      removePathForcibly (path </> "d")
      write path "d" "a file now"
      _ <- fixtureGit sandbox path ["rm", "-q", "--cached", "a"]
      plan <- planFor sandbox WithUntracked path
      planChanges plan @?= [Change "a" Deleted InIndex, Change "d/x" Deleted InIndex, Change "link" Added FromUntracked]
      sort (planLeftOut plan) @?= [LeftOut "a" RemovedFromIndex, LeftOut "d" BlockedByTrackedPath, LeftOut "nest/" NestedRepository]
      how <- productGit sandbox []
      _ <- commitPlanned how path "x" plan
      committed sandbox path >>= (@?= [("a", Deleted), ("d/x", Deleted), ("link", Added)])
      entry <- fixtureGit sandbox path ["ls-tree", "HEAD", "link"]
      assertBool (show entry) ("120000 blob" `B.isPrefixOf` entry)
  , testCase "an undo that Git refuses is reported, and the next plan names what was left" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
          lock = path </> ".git" </> "index.lock"
      plan <- planFor sandbox WithUntracked path
      how <- productGit sandbox []
      prepared <- gitWith how path ["update-index", "--add", "-z", "--stdin"] "new\0"
      assertBool (show prepared) (succeeded prepared)
      write (path </> ".git") "index.lock" ""
      undone <- undoPreparation how path ["new"]
      case undone of
        Left reason -> assertBool (show reason) ("index.lock" `B.isInfixOf` reason)
        Right ()    -> assertFailure "the undo ignored the lock"
      removeFile lock
      leftNamed sandbox path (planHead plan)
  , testCase "the program is killed while a hook holds the commit, and the hook rejects" $ held "exit 1" $ \sandbox path plan host -> do
      signalProcess sigKILL (fst host)
      _ <- waitForProcess (snd host)
      letGo sandbox
      hookEnded path
      leftNamed sandbox path (planHead plan)
  , testCase "the program is killed while a hook holds the commit, and the hook accepts" $ held "exit 0" $ \sandbox path plan host -> do
      signalProcess sigKILL (fst host)
      _ <- waitForProcess (snd host)
      letGo sandbox
      hookEnded path
      now <- eventually "the commit without its starter" $ do
        commit <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        lock <- doesPathExist (path </> ".git" </> "index.lock")
        return (if commit /= planHead plan && not lock then Just commit else Nothing)
      committed sandbox path >>= (@?= [("a", Modified), ("b", Modified), ("new", Added)])
      decision <- decideFor sandbox TrackedOnly path
      case decision of
        Publish next -> (planHead next, planChanges next, planExisting next) @?= (now, [], 1)
        other        -> assertFailure (show other)
  , testCase "Ctrl-C reaches Git and the hook, too: no commit, and the next plan names what was left" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      holdingHook sandbox path "exit 0"
      plan <- planFor sandbox WithUntracked path
      self <- getExecutablePath
      onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) self ["--commit-host", path] $ \terminal -> do
        waitFor terminal "committing"
        hookStarted path
        interrupt terminal
        code <- waitExit terminal
        when (code == ExitSuccess) $ assertFailure "the program ended as if nothing had happened"
      _ <- eventually "the end of the interrupted commit" $ do
        lock <- doesPathExist (path </> ".git" </> "index.lock")
        return (if lock then Nothing else Just ())
      letGo sandbox
      leftNamed sandbox path (planHead plan)
  , testCase "a commit command that fails after HEAD moved is not undone" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      writeHook (path </> ".git") "post-commit" ["kill -9 $PPID"]
      plan <- planFor sandbox WithUntracked path
      how <- productGit sandbox []
      ending <- commitPlanned how path "x" plan
      now <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      assertBool "HEAD did not move" (now /= planHead plan)
      ending @?= Unclear (Just now)
      fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "")
  , testCase "a commit command that succeeds and leaves HEAD where it was is undone" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      plan <- planFor sandbox WithUntracked path
      writeHook (path </> ".git") "post-commit" ["git reset --soft HEAD~1"]
      how <- productGit sandbox []
      ending <- commitPlanned how path "x" plan
      case ending of
        NotCommitted _ (Right ()) -> return ()
        other                     -> assertFailure (show other)
      -- The preparation is gone; that the tracked changes are now staged is the hook's doing.
      fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "M  a\nM  b\n?? new")
  ]
  where
    held verdict action = withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      holdingHook sandbox path verdict
      plan <- planFor sandbox WithUntracked path
      self <- getExecutablePath
      (_, Just out, _, process) <- createProcess (proc self ["--commit-host", path])
        { cwd = Just (sandboxRoot sandbox), env = Just (productEnvironment sandbox), std_in = NoStream, std_out = CreatePipe }
      hookStarted path
      pid <- maybe (assertFailure "the program ended early") return =<< getPid process
      action sandbox path plan (pid, process) :: IO ()
      hClose out

    holdingHook sandbox path verdict = do
      writeFile (sandboxRoot sandbox </> "hold-hook") ""
      writeHook (path </> ".git") "pre-commit"
        [ "turns=0", "while [ -e '" ++ sandboxRoot sandbox </> "hold-hook" ++ "' ]; do"
        , "  turns=$((turns + 1)); [ $turns -lt 3000 ] || exit 97", "  sleep 0.02", "done"
        , "echo ended >> '" ++ path </> ".git" </> "hook-ended" ++ "'", verdict ]
    letGo sandbox = removePathForcibly (sandboxRoot sandbox </> "hold-hook")
    hookStarted path = eventually "the start of the hook" $ appeared (path </> ".git" </> "hook-ran")
    hookEnded path = eventually "the end of the hook" $ appeared (path </> ".git" </> "hook-ended")
    appeared path = (\there -> if there then Just () else Nothing) <$> doesFileExist path

    -- HEAD is where it was, the untracked file is still in the index, and a tracked-only plan says so.
    leftNamed sandbox path before = do
      _ <- eventually "the end of the commit" $ do
        lock <- doesPathExist (path </> ".git" </> "index.lock")
        return (if lock then Nothing else Just ())
      fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= before)
      next <- planFor sandbox TrackedOnly path
      planChanges next @?= [Change "a" Modified InIndex, Change "b" Modified InIndex, Change "new" Added InIndex]

-- ---------------------------------------------------------------------------
-- Pushing one branch

pushTests :: TestTree
pushTests = testGroup "a push of one commit to one branch"
  [ testCase "moves no other branch, tag or repository, whatever is configured" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git' = fixtureGit sandbox path
      _ <- git' ["config", "push.default", "matching"]
      _ <- git' ["config", "push.followTags", "true"]
      _ <- git' ["checkout", "-q", "-b", "second"]
      _ <- git' ["push", "-q", "-u", "origin", "second"]
      write path "b" "second\n"
      commitAll sandbox path "ahead on second"
      _ <- git' ["checkout", "-q", "main"]
      write path "a" "two\n"
      commitAll sandbox path "ahead on main"
      _ <- git' ["tag", "-a", "-m", "tag", "v1"]
      before <- remoteReferences sandbox (repoRemote repo)
      plan <- planFor sandbox TrackedOnly path
      how <- productGit sandbox []
      result <- pushPlanned how path plan (planHead plan)
      assertBool (show result) (succeeded result)
      after <- remoteReferences sandbox (repoRemote repo)
      after @?= Map.insert "refs/heads/main" (planHead plan) before
      decideFor sandbox TrackedOnly path >>= (@?= NothingToDo 0 [])
  , testGroup "submodules"
      [ testCase (key ++ "=" ++ value) $ withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "repo"
          let path = repoPath repo
          withSubmodule sandbox path
          _ <- fixtureGit sandbox path ["push", "-q"]
          moveSubmodule sandbox path
          commitAll sandbox path "use it"
          _ <- fixtureGit sandbox path ["config", key, value]
          submoduleRemote <- C.unpack <$> fixtureGit sandbox (path </> "sub") ["config", "remote.origin.url"]
          before <- remoteReferences sandbox submoduleRemote
          plan <- planFor sandbox TrackedOnly path
          how <- productGit sandbox []
          result <- pushPlanned how path plan (planHead plan)
          remoteReferences sandbox submoduleRemote >>= (@?= before)
          succeeded result @?= goes
          published <- Map.lookup "refs/heads/main" <$> remoteReferences sandbox (repoRemote repo)
          published @?= Just (if goes then planHead plan else planUpstreamCommit plan)
          -- The commit id in place of a branch name already keeps Git from pushing the submodule, with a message
          -- nobody understands. That the push stopped at Git's check for unpublished submodule commits is the flag.
          unless goes $ assertBool (show result) ("The following submodule paths contain changes" `B.isInfixOf` errors result)
          -- The fixture could: the same push by name does move the submodule's remote where it is configured to.
          when (pushesSubmodule value) $ do
            _ <- fixtureGit sandbox path ["push", "-q", "origin", "HEAD:refs/heads/main"]
            moved <- remoteReferences sandbox submoduleRemote
            when (moved == before) $ assertFailure "the fixture never pushes its submodule"
      | (key, value, goes) <-
          [ ("push.recurseSubmodules", "on-demand", False), ("push.recurseSubmodules", "only", False)
          , ("push.recurseSubmodules", "check", False), ("submodule.recurse", "true", False)
          , ("push.recurseSubmodules", "no", True), ("submodule.recurse", "false", True) ] ]
  , testCase "a mirror remote cannot take a single branch, so it is skipped at the preview" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "a" "two\n"
      commitAll sandbox (repoPath repo) "ahead"
      plan <- planFor sandbox TrackedOnly (repoPath repo)
      _ <- fixtureGit sandbox (repoPath repo) ["config", "remote.origin.mirror", "true"]
      before <- remoteReferences sandbox (repoRemote repo)
      how <- productGit sandbox []
      result <- pushPlanned how (repoPath repo) plan (planHead plan)
      succeeded result @?= False
      remoteReferences sandbox (repoRemote repo) >>= (@?= before)
      decideFor sandbox TrackedOnly (repoPath repo) >>= (@?= Skipped (RemoteIsMirror "origin"))
  ]
  where pushesSubmodule = (`elem` ["on-demand", "only", "true"])

remoteReferences :: Sandbox -> FilePath -> IO (Map.Map ByteString ByteString)
remoteReferences sandbox remote = do
  listing <- fixtureGit sandbox remote ["for-each-ref", "--format=%(refname) %(objectname)"]
  return (Map.fromList [(name, B.drop 1 commit) | entry <- C.lines listing, let (name, commit) = C.break (== ' ') entry])
