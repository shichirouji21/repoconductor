{-# LANGUAGE OverloadedStrings #-}

module SandboxTests (sandboxTests, commitHost, alterations, leftNamed, faultyGit) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Directory
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Posix.Files (createSymbolicLink, setFileMode)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process
import qualified EvidenceTests
import qualified OverlapTests
import Publish.Decide
import Publish.Git hiding (git)
import qualified Publish.Git as Git
import Publish.Model
import Publish.Run
import Fixtures
import Sandbox
import ScopedTagTests (scopedTagTests)
import TagStoreTests (tagStoreTests)
import TagProcessTests (tagProcessTests)
import Test.Tasty hiding (after)
import Test.Tasty.HUnit

sandboxTests :: TestTree
sandboxTests = testGroup "sandbox"
  [ OverlapTests.tests, EvidenceTests.tests, scopedTagTests, tagStoreTests, tagProcessTests, harnessTests, writeFreeTests, operationTests, placeTests, upstreamTests, contentTests, nameTests
  , commitTests, recheckTests, heldBackTests, pushTests ]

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

-- ---------------------------------------------------------------------------

harnessTests :: TestTree
harnessTests = testGroup "harness"
  [ testCase "a sandbox goes with its case, unless somebody else owns the place" $
      forM_ [(kept, fails) | kept <- [False, True], fails <- [False, True]] $ \(kept, fails) -> do
        left <- newIORef ""
        ended <- try $ sandboxed kept $ \sandbox -> do
          writeIORef left (sandboxRoot sandbox)
          when fails $ throwIO (userError "a case that fails")
        either (const True) (const False) (ended :: Either IOException ()) @?= fails
        root <- readIORef left
        doesDirectoryExist (root </> "work") >>= (@?= kept)
        when kept $ removePathForcibly root
  , testCase "stops at a path outside the sandbox, a link that leads out included" $ withSandbox $ \sandbox -> do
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
  , testCase "a safety probe without a complete answer stops, whatever it printed" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let check broken = requireSafeRepositories broken (productEnvironment sandbox) (scanRoot sandbox)
          place = "--show-toplevel"
          addresses = "--get-regexp"
      forM_ (zip [1 :: Int ..]
        [ (place, "echo 'fatal: stand-in' >&2; exit 70"), (place, "printf '%s\\n' \"$PWD\"; exit 1"), (place, "kill -9 $$")
        , (place, "exit 0"), (place, "printf '%s' \"$PWD\"; exit 0"), (place, "echo work; exit 0")
        , (place, "echo 'fatal: detected dubious ownership in repository' >&2; exit 128")
        -- What Git says of the empty .git below, about a repository that is there.
        , (place, "echo 'fatal: not a git repository (or any of the parent directories): .git' >&2; exit 128")
        , (addresses, "echo 'fatal: stand-in' >&2; exit 70"), (addresses, "echo 'error: stand-in' >&2; exit 1")
        , (addresses, "printf 'remote.origin.url\\n%s\\0' \"$PWD\"; exit 3"), (addresses, "kill -9 $$")
        , (addresses, "exit 0"), (addresses, "printf 'remote.origin.url\\n%s' \"$PWD\"; exit 0")
        , (addresses, "printf 'remote.origin.url\\0'; exit 0") ]) $ \(n, (query, fault)) -> do
          broken <- faultyGit sandbox ("git-fault-" ++ show n) query fault
          result <- try (check broken)
          case result of
            Left (OutsideSandbox why) | (if query == place then "the place" else "where it pushes") `isPrefixOf` why -> return ()
            _ -> assertFailure (show (query, fault, result))
      -- The same stand-in without a fault, and the fixtures that legitimately have no answer.
      faultyGit sandbox "git-no-fault" "never-asked" "exit 70" >>= check
      _ <- fixtureGit sandbox (repoPath repo) ["remote", "remove", "origin"]
      check sandbox
      let invalid = scanRoot sandbox </> "no-repository" </> ".git"
      createDirectoryIfMissing True invalid
      check sandbox
      -- As soon as there is something in it, it is no longer the fixture that was meant to have no answer.
      writeFile (invalid </> "HEAD") "unreadable\n"
      stopsAt (check sandbox)
  , testCase "an address that is not ASCII is followed to where it really leads" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let check = requireSafeRepositories sandbox (productEnvironment sandbox) (scanRoot sandbox)
          link = sandboxRoot sandbox </> "w\233g"
      _ <- fixtureGit sandbox (repoPath repo) ["config", "remote.origin.pushurl", link]
      createSymbolicLink (repoRemote repo) link
      check
      removeFile link
      createSymbolicLink "/usr" link
      stopsAt check
      stopsAt (snapshot sandbox (repoPath repo))
  , testCase "a snapshot sees the references of a remote whose path is not ASCII" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "r\233 po"
      before <- snapshot sandbox (repoPath repo)
      _ <- fixtureGit sandbox (repoRemote repo) ["update-ref", "refs/heads/more", "refs/heads/main"]
      after <- snapshot sandbox (repoPath repo)
      case differences before after of
        [one] | "refs/heads/more: " `isInfixOf` one -> return ()
        other -> assertFailure ("not exactly the new branch of the remote: " ++ unlines other)
  , testCase "a snapshot is not made of failed probes or of a remote that is not there" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      forM_ (zip [1 :: Int ..] ["ls-files", "for-each-ref", "config"]) $ \(n, query) -> do
        broken <- faultyGit sandbox ("git-blind-" ++ show n) query "exit 70"
        failsWith ("git " ++ query) (snapshot broken (repoPath repo))
      _ <- snapshot sandbox (repoPath repo)
      let reference = repoRemote repo </> "refs" </> "heads" </> "main"
      setFileMode reference 0
      failsWith "cannot read remote " (snapshot sandbox (repoPath repo))
      setFileMode reference 0o644
      _ <- snapshot sandbox (repoPath repo)
      removePathForcibly (repoRemote repo)
      failsWith "there is no remote at " (snapshot sandbox (repoPath repo))
  , testCase "Git's maintenance is off for fixtures, the remote's side included, and as usual for the program" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let trace = sandboxRoot sandbox </> "trace"
          commands = [["commit", "-q", "--allow-empty", "-m", "more"], ["push", "-q"], ["fetch", "-q"]]
          maintained run = forM commands $ \arguments -> do
            () <- run arguments
            found <- B.isInfixOf "\"maintenance\"" <$> B.readFile trace
            removeFile trace
            return found
          asTheProgram arguments = do
            (code, _, said) <- readCreateProcessWithExitCode (fixtureProcess (realGit sandbox) arguments)
              { cwd = Just (repoPath repo), env = Just (productEnvironment sandbox) } ""
            unless (code == ExitSuccess) $ assertFailure said
      -- Git takes the place for its trace from this file, too. In the foreground nothing outlives the test.
      appendFile (sandboxRoot sandbox </> "gitconfig") $ unlines
        ["[trace2]", "\teventTarget = " ++ trace, "[maintenance]", "\tautoDetach = false", "[gc]", "\tautoDetach = false"]
      maintained (void . fixtureGit sandbox (repoPath repo)) >>= (@?= [False, False, False])
      maintained asTheProgram >>= (@?= [True, True, True])
  , testCase "a held call that gives up is told from one that is released, and from an earlier hold" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let start program arguments = do
            (_, _, _, process) <- createProcess (fixtureProcess (sandboxRoot sandbox </> "bin" </> program) arguments)
              { cwd = Just (repoPath repo), env = Just (productEnvironment sandbox), std_out = NoStream, std_err = NoStream }
            return process
      forM_ [("status", start "git" ["status"]), ("manual", start "hold-manual" [])] $ \(command, call) -> do
        failsWith "was never held" (stillHeld sandbox command)
        -- Released.
        holdCommand sandbox command
        first <- call
        _ <- waitHeld sandbox command 1
        stillHeld sandbox command
        releaseCommand sandbox command
        endedByRelease sandbox command
        waitForProcess first >>= (@?= ExitSuccess)
        -- Held again: the released call of before does not count for this hold. One of two is let go.
        holdCommand sandbox command
        failsWith "not held any more" (stillHeld sandbox command)
        [second, third] <- mapM (const call) [1, 2 :: Int]
        _ <- waitHeld sandbox command 3
        stillHeld sandbox command
        releaseOne sandbox command
        eventually "one of two to go on" $
          (\codes -> if length (filter (== Just ExitSuccess) codes) == 1 then Just () else Nothing) <$> mapM getProcessExitCode [second, third]
        failsWith "not held any more" (stillHeld sandbox command)
        releaseCommand sandbox command
        endedByRelease sandbox command
        mapM waitForProcess [second, third] >>= (@?= [ExitSuccess, ExitSuccess])
        -- Never released: it gives up, and a release that comes afterwards does not make that good.
        limitHolds sandbox 3
        holdCommand sandbox command
        fourth <- call
        waitForProcess fourth >>= (@?= ExitFailure 97)
        failsWith "not held any more" (stillHeld sandbox command)
        failsWith "gave up" (endedByRelease sandbox command)
        releaseCommand sandbox command
        failsWith "gave up" (endedByRelease sandbox command)
        limitHolds sandbox 3000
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
      (_, _, _, process) <- createProcess (fixtureProcess (sandboxRoot sandbox </> "bin" </> "git") ["commit", "--allow-empty", "-m", "x"])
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

    failsWith :: String -> IO a -> Assertion
    failsWith why action = do
      result <- try action
      case result of
        Left (HUnitFailure _ text) | why `isInfixOf` text -> return ()
                                   | otherwise            -> assertFailure ("another failure than " ++ show why ++ ": " ++ text)
        Right _ -> assertFailure ("accepted without " ++ show why)

-- | The sandbox with a stand-in for the harness's own Git that does the given lines where the query is among the
-- arguments and is the real Git otherwise.
faultyGit :: Sandbox -> String -> String -> String -> IO Sandbox
faultyGit sandbox name query fault = do
  let program = sandboxRoot sandbox </> name
  writeProgram program ["#!/bin/sh", "case \" $* \" in *\" " ++ query ++ " \"*) " ++ fault ++ ";; esac"
    , "exec '" ++ realGit sandbox ++ "' \"$@\""]
  return sandbox { realGit = program }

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
      _ <- fixtureGit sandbox path ["update-ref", "refs/heads/REVERT_HEAD", "HEAD"]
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
      publishNow sandbox TrackedOnly path plan >>= isPublished
      committed sandbox path >>= (@?= [("b", Modified)])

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
      writeProgram failing
        [ "#!/bin/sh", "case \"$*\" in *get-url*) echo 'no address today' >&2; exit 3;; esac"
        , "exec '" ++ sandboxRoot sandbox </> "bin" </> "git" ++ "' \"$@\"" ]
      decision >>= (@?= Refused [Unreadable "git remote get-url exited with status 3: no address today"])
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
      publishNow sandbox TrackedOnly clean plan >>= isPublished

-- ---------------------------------------------------------------------------
-- Plan and commit agree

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
      forM_ oddNames $ \name -> writeRaw sandbox path name "x"
      plan <- planOf =<< decideWith sandbox more WithUntracked path
      planChanges plan @?= [Change name Added FromUntracked | name <- oddNames]
      -- After the re-check a file appears that *.txt would match as a pattern.
      outcome <- publishingWith more sandbox WithUntracked path plan $ \running -> do
        holdCommand sandbox "update-index"
        started running
        _ <- waitHeld sandbox "update-index" 1
        writeRaw sandbox path "x.txt" "appeared later"
        releaseCommand sandbox "update-index"
      isPublished outcome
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
  ]
  ++
  [ testCase ("directory, branch and file names stay exact with the encoding " ++ encoding) $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "r\233 po"
      let path = repoPath repo
          branch = "br\228nch"
      _ <- fixtureGit sandbox path ["checkout", "-q", "-b", branch]
      _ <- fixtureGit sandbox path ["push", "-q", "-u", "origin", branch]
      writeRaw sandbox path "caf\xc3\xa9" "x"
      self <- getExecutablePath
      -- A process of its own, because the encoding is one for the whole program.
      (code, out, err) <- readCreateProcessWithExitCode (fixtureProcess self ["--commit-host", path])
        { cwd = Just (sandboxRoot sandbox)
        , env = Just (("REPOCONDUCTOR_SUITE_ENCODING", encoding) : productEnvironment sandbox) } ""
      (code, err) @?= (ExitSuccess, "")
      case lines out of
        [used, outcome] | ("encoding " ++ encoding) `isPrefixOf` used, "Published" `isPrefixOf` outcome -> return ()
        _ -> assertFailure out
      committed sandbox path >>= (@?= [("caf\xc3\xa9", Added)])
      new <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      Map.lookup "refs/heads/br\xc3\xa4nch" <$> remoteReferences sandbox (repoRemote repo) >>= (@?= Just new)
  | encoding <- ["ISO-8859-1", "UTF-8"] ]
  ++
  [ testCase "a branch name that this encoding cannot pass on is refused, its files are not the problem" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "r\233 po"
      let path = repoPath repo
          host = do
            self <- getExecutablePath
            (code, out, err) <- readCreateProcessWithExitCode (fixtureProcess self ["--commit-host", path])
              { cwd = Just (sandboxRoot sandbox)
              , env = Just (("REPOCONDUCTOR_SUITE_ENCODING", "ASCII") : productEnvironment sandbox) } ""
            (code, err) @?= (ExitSuccess, "")
            return (drop 1 (lines out))
      writeRaw sandbox path "caf\xc3\xa9" "x"
      _ <- fixtureGit sandbox path ["checkout", "-q", "-b", "br\228nch"]
      _ <- fixtureGit sandbox path ["push", "-q", "-u", "origin", "br\228nch"]
      before <- snapshot sandbox path
      published <- remoteReferences sandbox (repoRemote repo)
      Map.keys published @?= ["refs/heads/br\xc3\xa4nch", "refs/heads/main"]
      host >>= (@?= ["Refused [Unreadable \"a name cannot be passed to Git exactly in this locale\"]"])
      snapshot sandbox path >>= assertUnchanged "the repository" before
      remoteReferences sandbox (repoRemote repo) >>= (@?= published)
      _ <- fixtureGit sandbox path ["checkout", "-q", "main"]
      map (take 9) <$> host >>= (@?= ["Published"])
      committed sandbox path >>= (@?= [("caf\xc3\xa9", Added)])
      new <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.insert "refs/heads/main" new published)
  , testCase "an upstream name that is not UTF-8 never becomes another branch" $ withSandbox $ \sandbox -> do
      -- The names differ in one byte only, and without it the push would go to main.
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          gitDirectory = path </> ".git"
      _ <- fixtureGit sandbox path ["checkout", "-q", "-b", "work"]
      commit <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      B.appendFile (gitDirectory </> "packed-refs") (commit <> " refs/remotes/origin/main\xff\n")
      B.appendFile (gitDirectory </> "config")
        "[push]\n\tdefault = upstream\n[branch \"work\"]\n\tremote = origin\n\tmerge = refs/heads/main\xff\n"
      write path "a" "two\n"
      before <- remoteReferences sandbox (repoRemote repo)
      decision <- decideFor sandbox TrackedOnly path
      decision @?= Refused [Unreadable "a name cannot be passed to Git exactly in this locale"]
      remoteReferences sandbox (repoRemote repo) >>= (@?= before)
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
      publish how WithUntracked "many" path plan >>= isPublished
      map fst <$> committed sandbox path >>= (@?= names)
  , testCase "a named file that becomes a directory after the re-check is not followed into it" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      write path "one" "x"
      write path "two" "x"
      plan <- planFor sandbox WithUntracked path
      outcome <- publishing sandbox WithUntracked path plan $ \running -> do
        holdCommand sandbox "update-index"
        started running
        _ <- waitHeld sandbox "update-index" 1
        removeFile (path </> "two")
        write path "two/inside" "x"
        releaseCommand sandbox "update-index"
      case outcome of
        NotCommitted reason [] -> assertBool (show reason) ("is a directory" `B.isInfixOf` reason)
        other                  -> assertFailure (show other)
      fixtureGit sandbox path ["status", "--porcelain", "-uall"] >>= (@?= "?? one\n?? two/inside")
      fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= planHead plan)
  ]
  where
    -- The tests' own file names are bytes; the file system calls take strings in the locale's encoding.
    writeRaw sandbox directory name content = do
      requireInside sandbox "a fixture's directory" directory
      let script = "mkdir -p \"$(dirname -- \"$1\")\" && printf %s \"$2\" > \"$1\""
      (_, _, _, process) <- createProcess (fixtureProcess "/bin/sh" ["-c", script, "sh", "./" ++ decodeLocal name, content])
        { cwd = Just directory, env = Just (fixtureEnvironment sandbox) }
      code <- waitForProcess process
      unless (code == ExitSuccess) $ assertFailure ("fixture: cannot write " ++ show name)
    decodeLocal = T.unpack . T.decodeUtf8

-- ---------------------------------------------------------------------------
-- Carrying out a plan

isPublished :: Outcome -> Assertion
isPublished (Published _ _) = return ()
isPublished other           = assertFailure ("not published: " ++ show other)

publishNow :: Sandbox -> Inclusion -> FilePath -> Plan -> IO Outcome
publishNow = publishWith []

publishWith :: [(String, String)] -> Sandbox -> Inclusion -> FilePath -> Plan -> IO Outcome
publishWith more sandbox inclusion path plan = do
  requireSafeRepositories sandbox (productEnvironment sandbox) path
  how <- productGit sandbox more
  publish how inclusion "message" path plan

-- | Runs a publish next to a test that holds one of its steps. The test starts it once its hold is in place.
publishing :: Sandbox -> Inclusion -> FilePath -> Plan -> (MVar () -> IO ()) -> IO Outcome
publishing = publishingWith []

publishingWith :: [(String, String)] -> Sandbox -> Inclusion -> FilePath -> Plan -> (MVar () -> IO ()) -> IO Outcome
publishingWith more sandbox inclusion path plan during = do
  start <- newEmptyMVar
  withAsync (takeMVar start >> publishWith more sandbox inclusion path plan) $ \running -> during start >> wait running

started :: MVar () -> IO ()
started start = putMVar start ()

-- | Changes something after the re-check and before the commit command does its work.
whileCommitting :: Sandbox -> Inclusion -> FilePath -> Plan -> IO () -> IO Outcome
whileCommitting sandbox inclusion path plan change = publishing sandbox inclusion path plan $ \running -> do
  holdCommand sandbox "commit"
  started running
  _ <- waitHeld sandbox "commit" 1
  change
  releaseCommand sandbox "commit"

commitTests :: TestTree
commitTests = testGroup "the commit" $
  [ testCase ("a rejecting " ++ hook ++ " hook leaves the split and the untracked files as they were") $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      writeHook (path </> ".git") hook ["echo no >&2", "exit 1"]
      forM_ [TrackedOnly, WithUntracked] $ \inclusion -> do
        plan <- planFor sandbox inclusion path
        before <- snapshot sandbox path
        forgetCalls sandbox
        publishNow sandbox inclusion path plan >>= (@?= NotCommitted "no" [])
        snapshot sandbox path >>= assertUnchanged "the repository" before
        calls <- map callArguments . writingCalls <$> recordedCalls sandbox
        sort calls @?= sort (["commit", "-a", "-m", "message"] : if inclusion == TrackedOnly then [] else
          [["update-index", "--add", "-z", "--stdin"], ["update-index", "--force-remove", "-z", "--stdin"]])
      ran <- B.readFile (path </> ".git" </> "hook-ran")
      length (C.lines ran) @?= 2
      -- Without the hook the same repository is published.
      removeFile (path </> ".git" </> "hooks" </> hook)
      planFor sandbox WithUntracked path >>= publishNow sandbox WithUntracked path >>= isPublished
      committed sandbox path >>= (@?= [("a", Modified), ("b", Modified), ("new", Added)])
  | hook <- ["pre-commit", "commit-msg"] ]
  ++
  [ testCase "tracked files only: nothing is staged beforehand, and untracked and ignored files stay out" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      plan <- planFor sandbox TrackedOnly path
      forgetCalls sandbox
      outcome <- publishNow sandbox TrackedOnly path plan
      new <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      outcome @?= Published (Just new) 0
      committed sandbox path >>= (@?= [("a", Modified), ("b", Modified)])
      fixtureGit sandbox path ["status", "--porcelain", "--ignored"] >>= (@?= "?? new\n!! ignored")
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.fromList [("refs/heads/main", new)])
      calls <- map callArguments . writingCalls <$> recordedCalls sandbox
      sort calls @?= sort
        [ ["commit", "-a", "-m", "message"]
        , ["push", "--no-follow-tags", "--recurse-submodules=no", "--", "origin", new <> ":refs/heads/main"] ]
  , testCase "a symbolic link is added as a link; what cannot be added is left out by name and counts as untracked" $ withSandbox $ \sandbox -> do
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
      planUntracked <$> planFor sandbox TrackedOnly path >>= (@?= 3)
      plan <- planFor sandbox WithUntracked path
      planUntracked plan @?= 2
      planChanges plan @?= [Change "a" Deleted InIndex, Change "d/x" Deleted InIndex, Change "link" Added FromUntracked]
      sort (planLeftOut plan) @?= [LeftOut "a" RemovedFromIndex, LeftOut "d" BlockedByTrackedPath, LeftOut "nest/" NestedRepository]
      publishNow sandbox WithUntracked path plan >>= isPublished
      committed sandbox path >>= (@?= [("a", Deleted), ("d/x", Deleted), ("link", Added)])
      entry <- fixtureGit sandbox path ["ls-tree", "HEAD", "link"]
      assertBool (show entry) ("120000 blob" `B.isPrefixOf` entry)
  , testCase "an undo that Git refuses is reported by name, and the next plan names what was left" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      writeHook (path </> ".git") "pre-commit" ["echo no >&2", "exit 1"]
      plan <- planFor sandbox WithUntracked path
      outcome <- publishing sandbox WithUntracked path plan $ \running -> do
        holdCommand sandbox "commit"
        started running
        _ <- waitHeld sandbox "commit" 1
        holdCommand sandbox "update-index"
        releaseCommand sandbox "commit"
        _ <- waitHeld sandbox "update-index" 1
        write (path </> ".git") "index.lock" ""
        releaseCommand sandbox "update-index"
      outcome @?= NotCommitted "no" ["new"]
      removeFile (path </> ".git" </> "index.lock")
      leftNamed sandbox path (planHead plan)
  , testCase "a commit command that fails after HEAD moved is not undone and claims no commit" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      writeHook (path </> ".git") "post-commit" ["kill -9 $PPID"]
      plan <- planFor sandbox WithUntracked path
      before <- remoteReferences sandbox (repoRemote repo)
      outcome <- publishNow sandbox WithUntracked path plan
      now <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      assertBool "HEAD did not move" (now /= planHead plan)
      case outcome of
        CommitUnclear False headNow _ (Staged []) -> headNow @?= Just now
        other                            -> assertFailure (show other)
      fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "")
      remoteReferences sandbox (repoRemote repo) >>= (@?= before)
  , testCase "a git that is gone before the commit or before the push is not reported as if it had run" $
      -- The last question before each of the two, and which one of its kind it is.
      forM_ [("config --null", 2, "commit"), ("remote get-url --push", 3, "push")] $ \(question, number, step) -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "repo"
        let path = repoPath repo
        write path "a" "changed\n"
        plan <- planFor sandbox TrackedOnly path
        before <- snapshot sandbox path
        remote <- remoteReferences sandbox (repoRemote repo)
        installGitWrapper sandbox
          [ "case \"$*\" in '" ++ question ++ "'*) echo >> \"$root/asked\""
          , "[ \"$(/usr/bin/wc -l < \"$root/asked\")\" -ne " ++ show (number :: Int) ++ " ] || /bin/rm \"$root/bin/git\";; esac" ]
        outcome <- publishNow sandbox TrackedOnly path plan
        let gone = "Git did not start: not found or not executable on PATH"
        case outcome of
          NotStarted why | step == ("commit" :: String) -> do
            why @?= gone
            snapshot sandbox path >>= assertUnchanged "the repository" before
          NotPushed (Just new) (HeldBack [CannotCheck why]) _ | step == "push" -> do
            why @?= gone
            fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= new)
          _ -> assertFailure (step ++ ": " ++ show outcome)
        remoteReferences sandbox (repoRemote repo) >>= (@?= remote)
  , testCase "a rejected commit while HEAD moved is not undone, and the files left staged are named" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
          git = fixtureGit sandbox path
      writeHook (path </> ".git") "pre-commit" ["echo no >&2", "exit 1"]
      plan <- planFor sandbox WithUntracked path
      outcome <- whileCommitting sandbox WithUntracked path plan $ do
        tree <- git ["rev-parse", "HEAD^{tree}"]
        between <- git ["commit-tree", "-p", "HEAD", "-m", "between", C.unpack tree]
        () <$ git ["update-ref", "refs/heads/main", C.unpack between]
      now <- git ["rev-parse", "HEAD"]
      outcome @?= CommitUnclear False (Just now) "no" (Staged ["new"])
      git ["diff", "--cached", "--name-status", "--", "new"] >>= (@?= "A\tnew")
  , testCase "a commit command that succeeds and leaves HEAD where it was is undone and claims no commit" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      plan <- planFor sandbox WithUntracked path
      writeHook (path </> ".git") "post-commit" ["git reset --soft HEAD~1"]
      before <- remoteReferences sandbox (repoRemote repo)
      outcome <- publishNow sandbox WithUntracked path plan
      case outcome of
        CommitUnclear True headNow _ (Staged []) -> headNow @?= Just (planHead plan)
        other                           -> assertFailure (show other)
      -- The preparation is gone; that the tracked changes are now staged is the hook's doing.
      fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "M  a\nM  b\n?? new")
      remoteReferences sandbox (repoRemote repo) >>= (@?= before)
  , testCase "the program is killed while a hook holds the commit, and the hook rejects" $ killed "exit 1" $ \sandbox path plan _ ->
      leftNamed sandbox path (planHead plan)
  , testCase "the program is killed while a hook holds the commit, and the hook accepts" $ killed "exit 0" $ \sandbox path plan repo -> do
      now <- eventually "the commit without its starter" $ do
        commit <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        lock <- doesPathExist (path </> ".git" </> "index.lock")
        return (if commit /= planHead plan && not lock then Just commit else Nothing)
      committed sandbox path >>= (@?= [("a", Modified), ("b", Modified), ("new", Added)])
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.fromList [("refs/heads/main", planUpstreamCommit plan)])
      next <- planFor sandbox TrackedOnly path
      (planHead next, planChanges next, planExisting next) @?= (now, [], 1)
  ]
  where
    killed verdict check = withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      holdingHook sandbox path verdict
      plan <- planFor sandbox WithUntracked path
      self <- getExecutablePath
      (_, Just out, _, process) <- createProcess (fixtureProcess self ["--commit-host", path])
        { cwd = Just (sandboxRoot sandbox), env = Just (productEnvironment sandbox), std_in = NoStream, std_out = CreatePipe }
      hookStarted path
      pid <- maybe (assertFailure "the program ended early") return =<< getPid process
      signalProcess sigKILL pid
      _ <- waitForProcess process
      letGo sandbox
      hookEnded path
      () <- check sandbox path plan repo
      hClose out

-- | HEAD is where it was, the untracked file of a 'mixed' repository is still in the index, and a tracked-only plan
-- says so.
leftNamed :: Sandbox -> FilePath -> CommitId -> Assertion
leftNamed sandbox path before = do
  _ <- eventually "the end of the commit" $ do
    lock <- doesPathExist (path </> ".git" </> "index.lock")
    return (if lock then Nothing else Just ())
  fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= before)
  next <- planFor sandbox TrackedOnly path
  planChanges next @?= [Change "a" Modified InIndex, Change "b" Modified InIndex, Change "new" Added InIndex]

-- | A process of its own that publishes one repository with its untracked files, to be killed.
commitHost :: FilePath -> IO ()
commitHost directory = do
  getFileSystemEncoding >>= putStrLn . ("encoding " ++) . show
  opened <- openGit
  case opened of
    Left trouble -> C.putStrLn trouble
    Right how -> do
      decision <- decide WithUntracked <$> observe how directory
      case decision of
        Publish plan -> publish how WithUntracked "held" directory plan >>= print
        other        -> print other

-- ---------------------------------------------------------------------------
-- What changed in between

-- | The re-check when the repository's turn comes. Each change makes the confirmed plan wrong in one respect.
recheckTests :: TestTree
recheckTests = testGroup "the re-check"
  ([ testCase name $ withSandbox $ \sandbox -> do
       repo <- mixed sandbox "repo"
       let path = repoPath repo
       plan <- planFor sandbox inclusion path
       change sandbox repo
       before <- snapshot sandbox path
       outcome <- publishNow sandbox inclusion path plan
       case outcome of
         ChangedSince found | expected plan found -> return ()
         other -> assertFailure ("unexpected: " ++ show other)
       snapshot sandbox path >>= assertUnchanged "the repository" before
   | (name, inclusion, change, expected) <- alterations ]
   ++
   [ testCase "a new untracked file does not matter when untracked files are left out" $ withSandbox $ \sandbox -> do
       repo <- mixed sandbox "repo"
       plan <- planFor sandbox TrackedOnly (repoPath repo)
       write (repoPath repo) "newer" "x"
       publishNow sandbox TrackedOnly (repoPath repo) plan >>= isPublished
       committed sandbox (repoPath repo) >>= (@?= [("a", Modified), ("b", Modified)])
   , testCase "of two worktrees with one upstream the second is refused, with two both are published" $ withSandbox $ \sandbox -> do
       repo <- newRepo sandbox "repo"
       let path = repoPath repo
           linked name = scanRoot sandbox </> name
           git = fixtureGit sandbox
       _ <- git path ["config", "push.default", "upstream"]
       _ <- git path ["worktree", "add", "-q", "-b", "same", linked "same", "main"]
       _ <- git (linked "same") ["branch", "-q", "--set-upstream-to=origin/main"]
       _ <- git path ["worktree", "add", "-q", "-b", "own", linked "own", "main"]
       _ <- git (linked "own") ["push", "-q", "-u", "origin", "own"]
       forM_ [path, linked "same", linked "own"] $ \place -> write place "a" (C.pack place)
       plans <- mapM (planFor sandbox TrackedOnly) [path, linked "same", linked "own"]
       case plans of
         [first, second, third] -> do
           publishNow sandbox TrackedOnly path first >>= isPublished
           moved <- fixtureGit sandbox path ["rev-parse", "HEAD"]
           publishNow sandbox TrackedOnly (linked "same") second >>= (@?= ChangedSince [NowDecided (Skipped (IsBehind 1))])
           publishNow sandbox TrackedOnly (linked "own") third >>= isPublished
           Map.lookup "refs/heads/main" <$> remoteReferences sandbox (repoRemote repo) >>= (@?= Just moved)
         _ -> assertFailure "three plans"
   ])

-- | Name, mode, change, and whether the reported differences are the right ones.
alterations :: [(String, Inclusion, Sandbox -> Repo -> IO (), Plan -> [Difference] -> Bool)]
alterations =
  [ ("a new commit", TrackedOnly, \sandbox repo -> git sandbox repo ["commit", "-q", "--allow-empty", "-m", "x"], \_ found -> case found of
      [HeadNowAt _, ExistingNow 1] -> True
      _                            -> False)
  , ("another branch at the same commit", TrackedOnly, \sandbox repo -> do
      git sandbox repo ["push", "-q", "origin", "main:side"]
      git sandbox repo ["checkout", "-q", "-b", "side", "--track", "origin/side"], \_ found -> case found of
        [NowOnBranch "refs/heads/side", UpstreamNow "refs/remotes/origin/side"] -> True
        _                                                                      -> False)
  , ("a merge started", TrackedOnly, \sandbox repo ->
      fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD"] >>= write (repoPath repo </> ".git") "MERGE_HEAD" . (<> "\n"), \_ found ->
        found == [NowDecided (Refused [Unfinished (InProgress Merge "MERGE_HEAD")])])
  , ("one more changed path", TrackedOnly, \_ repo -> write (repoPath repo) ".gitignore" "ignored\nmore\n", \_ found ->
      found == [PathsNow [Change ".gitignore" Modified InIndex] []])
  , ("a path whose kind of change differs", TrackedOnly, \_ repo -> removeFile (repoPath repo </> "b"), \_ found ->
      found == [PathsNow [Change "b" Deleted InIndex] [Change "b" Modified InIndex]])
  , ("a new untracked file while they are included", WithUntracked, \_ repo -> write (repoPath repo) "newer" "x", \_ found ->
      found == [PathsNow [Change "newer" Added FromUntracked] []])
  , ("a nested repository while untracked files are included", WithUntracked, \sandbox repo -> do
      createDirectory (repoPath repo </> "nest")
      () <$ fixtureGit sandbox (repoPath repo </> "nest") ["init", "-q"], \_ found ->
        found == [LeftOutNow [LeftOut "nest/" NestedRepository]])
  , ("another push address", TrackedOnly, \sandbox repo -> do
      other <- bareRemote sandbox "other"
      git sandbox repo ["config", "remote.origin.pushurl", other], \_ found -> case found of
        [PushesNowTo [address]] -> "other.git" `B.isSuffixOf` address
        _                       -> False)
  , ("an upstream that moved back, so that more commits would go out", TrackedOnly, \sandbox repo ->
      git sandbox repo ["update-ref", "refs/remotes/origin/main", "HEAD~1"], \_ found -> case found of
        [UpstreamNowAt _, ExistingNow 1] -> True
        _                                -> False)
  ]
  where git sandbox repo arguments = () <$ fixtureGit sandbox (repoPath repo) arguments

-- | The last look before the push. The commit exists by then; it stays, and nothing reaches the remote.
heldBackTests :: TestTree
heldBackTests = testGroup "the check before the push"
  [ testCase "a hook that adds a file" $ held (\_ repo ->
      writeHook (repoPath repo </> ".git") "pre-commit" ["echo x > extra", "git add extra"]) (\_ _ -> return ()) $ \_ found ->
        found == [UnconfirmedPaths [Change "extra" Added InIndex]]
  , testCase "a hook that turns a change into a deletion" $ held (\_ repo ->
      writeHook (repoPath repo </> ".git") "pre-commit" ["git rm -q --cached b"]) (\_ _ -> return ()) $ \_ found ->
        found == [UnconfirmedPaths [Change "b" Deleted InIndex]]
  , testCase "another commit below the new one" $ held nothing (\sandbox repo -> do
      tree <- fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD^{tree}"]
      between <- fixtureGit sandbox (repoPath repo) ["commit-tree", "-p", "HEAD", "-m", "between", C.unpack tree]
      () <$ fixtureGit sandbox (repoPath repo) ["update-ref", "refs/heads/main", C.unpack between]) $ \_ found -> case found of
        [OtherParents [_]] -> True
        _                  -> False
  , testCase "another branch checked out before the commit" $ held nothing (\sandbox repo ->
      () <$ fixtureGit sandbox (repoPath repo) ["checkout", "-q", "-b", "side"]) $ \plan found ->
        found == [OtherBranchCheckedOut (Just "refs/heads/side"), BranchPointsElsewhere (planHead plan)]
  , testCase "another push address" $ held nothing (\sandbox repo -> do
      other <- bareRemote sandbox "other"
      () <$ fixtureGit sandbox (repoPath repo) ["config", "--add", "remote.origin.pushurl", other]) $ \_ found -> case found of
        [OtherAddresses [address]] -> "other.git" `B.isSuffixOf` address
        _                          -> False
  , testCase "existing commits are held back when the branch has moved on" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      write path "a" "two\n"
      commitAll sandbox path "ahead"
      plan <- planFor sandbox TrackedOnly path
      before <- remoteReferences sandbox (repoRemote repo)
      outcome <- publishing sandbox TrackedOnly path plan $ \running -> do
        -- The re-check asks for the branch first; the next question about it comes before the push.
        holdCommand sandbox "symbolic-ref"
        started running
        _ <- waitHeld sandbox "symbolic-ref" 1
        releaseOne sandbox "symbolic-ref"
        _ <- waitHeld sandbox "symbolic-ref" 2
        write path "b" "two\n"
        commitAll sandbox path "one more"
        releaseCommand sandbox "symbolic-ref"
      now <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      outcome @?= NotPushed Nothing (HeldBack [BranchPointsElsewhere now]) (Right 2)
      remoteReferences sandbox (repoRemote repo) >>= (@?= before)
  ]
  where
    nothing _ _ = return ()
    held prepare during expected = withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      () <- prepare sandbox repo
      plan <- planFor sandbox TrackedOnly path
      before <- remoteReferences sandbox (repoRemote repo)
      outcome <- whileCommitting sandbox TrackedOnly path plan (during sandbox repo)
      now <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      case outcome of
        NotPushed (Just new) (HeldBack found) (Right _) | expected plan found -> new @?= now
        other -> assertFailure ("unexpected: " ++ show other)
      remoteReferences sandbox (repoRemote repo) >>= (@?= before)
      others <- listDirectory (sandboxRoot sandbox </> "remotes")
      forM_ (filter (== "other.git") others) $ \other ->
        remoteReferences sandbox (sandboxRoot sandbox </> "remotes" </> other) >>= (@?= Map.empty)

-- ---------------------------------------------------------------------------
-- Pushing one branch

-- | The files a and b changed and nothing else.
dirty :: Sandbox -> Repo -> IO Plan
dirty sandbox repo = do
  write (repoPath repo) "a" "two\n"
  planFor sandbox TrackedOnly (repoPath repo)

pushTests :: TestTree
pushTests = testGroup "the push moves one branch to one commit"
  [ testCase "no other branch and no tag, whatever is configured" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git = fixtureGit sandbox path
      _ <- git ["config", "push.default", "matching"]
      _ <- git ["config", "push.followTags", "true"]
      _ <- git ["checkout", "-q", "-b", "second"]
      _ <- git ["push", "-q", "-u", "origin", "second"]
      write path "b" "second\n"
      commitAll sandbox path "ahead on second"
      _ <- git ["checkout", "-q", "main"]
      write path "a" "two\n"
      commitAll sandbox path "ahead on main"
      _ <- git ["tag", "-a", "-m", "tag", "v1"]
      before <- remoteReferences sandbox (repoRemote repo)
      plan <- planFor sandbox TrackedOnly path
      configuration <- git ["config", "--local", "--list"]
      publishNow sandbox TrackedOnly path plan >>= (@?= Published Nothing 1)
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.insert "refs/heads/main" (planHead plan) before)
      git ["config", "--local", "--list"] >>= (@?= configuration)
      decideFor sandbox TrackedOnly path >>= (@?= NothingToDo 0 [])
  , testCase "existing commits go out although a file was staged and set back" $ withSandbox $ \sandbox -> do
      -- The status lists that file, but there is nothing to commit.
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      write path "b" "two\n"
      commitAll sandbox path "ahead"
      write path "a" "two\n"
      _ <- fixtureGit sandbox path ["add", "a"]
      write path "a" "one\n"
      fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "MM a")
      plan <- planFor sandbox TrackedOnly path
      publishNow sandbox TrackedOnly path plan >>= (@?= Published Nothing 1)
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.fromList [("refs/heads/main", planHead plan)])
      fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "MM a")
  , testCase "to the confirmed commit, not to whatever is checked out by then" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      plan <- dirty sandbox repo
      outcome <- publishing sandbox TrackedOnly path plan $ \running -> do
        holdCommand sandbox "push"
        started running
        _ <- waitHeld sandbox "push" 1
        write path "b" "later\n"
        commitAll sandbox path "later"
        releaseCommand sandbox "push"
      new <- fixtureGit sandbox path ["rev-parse", "HEAD~1"]
      outcome @?= Published (Just new) 0
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.fromList [("refs/heads/main", new)])
  , testCase "to the upstream's remote, whatever it is called, and not to origin" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let git = fixtureGit sandbox (repoPath repo)
      other <- bareRemote sandbox "other"
      _ <- git ["remote", "rename", "origin", "home"]
      _ <- git ["remote", "add", "origin", other]
      _ <- git ["push", "-q", "origin", "main"]
      before <- remoteReferences sandbox other
      dirty sandbox repo >>= publishNow sandbox TrackedOnly (repoPath repo) >>= isPublished
      new <- git ["rev-parse", "HEAD"]
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.fromList [("refs/heads/main", new)])
      remoteReferences sandbox other >>= (@?= before)
  , testCase "to the upstream branch, whatever the local one is called" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let git = fixtureGit sandbox (repoPath repo)
      _ <- git ["branch", "-m", "renamed"]
      _ <- git ["config", "push.default", "upstream"]
      dirty sandbox repo >>= publishNow sandbox TrackedOnly (repoPath repo) >>= isPublished
      new <- git ["rev-parse", "HEAD"]
      remoteReferences sandbox (repoRemote repo) >>= (@?= Map.fromList [("refs/heads/main", new)])
  , testGroup "to exactly the addresses the plan names"
      [ testCase name $ withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "repo"
          one <- bareRemote sandbox "one"
          two <- bareRemote sandbox "two"
          unrelated <- bareRemote sandbox "unrelated"
          forM_ [one, two] $ \address -> fixtureGit sandbox (repoPath repo) ["push", "-q", address, "main"]
          forM_ (settings (repoRemote repo) one two) $ \setting -> fixtureGit sandbox (repoPath repo) ("config" : setting)
          plan <- dirty sandbox repo
          planPushAddresses plan @?= map C.pack (receivers one two)
          publishNow sandbox TrackedOnly (repoPath repo) plan >>= isPublished
          new <- fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD"]
          forM_ [repoRemote repo, one, two] $ \address -> do
            points <- Map.lookup "refs/heads/main" <$> remoteReferences sandbox address
            (address, points) @?= (address, Just (if address `elem` receivers one two then new else planHead plan))
          remoteReferences sandbox unrelated >>= (@?= Map.empty)
      | (name, settings, receivers) <-
          [ ("one pushurl", \_ one _ -> [["remote.origin.pushurl", one]], \one _ -> [one])
          , ("two of them", \_ one two -> [["--add", "remote.origin.pushurl", one], ["--add", "remote.origin.pushurl", two]], \one two -> [one, two])
          , ("pushInsteadOf", \home' _ two -> [["url." ++ two ++ ".pushInsteadOf", home']], \_ two -> [two]) ] ]
  , testCase "GIT_CONFIG, which only git config obeys, hides neither a mirror nor a configured check" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          empty = [("GIT_CONFIG", sandboxRoot sandbox </> "empty")]
      writeFile (sandboxRoot sandbox </> "empty") ""
      _ <- fixtureGit sandbox path ["config", "remote.origin.mirror", "true"]
      write path "a" "two\n"
      decideWith sandbox empty TrackedOnly path >>= (@?= Skipped (RemoteIsMirror "origin"))
      _ <- fixtureGit sandbox path ["config", "--unset", "remote.origin.mirror"]
      _ <- fixtureGit sandbox path ["config", "push.recurseSubmodules", "check"]
      plan <- planOf =<< decideWith sandbox empty TrackedOnly path
      forgetCalls sandbox
      publishWith empty sandbox TrackedOnly path plan >>= isPublished
      pushes <- filter ((== ["push"]) . take 1) . map callArguments <$> recordedCalls sandbox
      map (take 3) pushes @?= [["push", "--no-follow-tags", "--recurse-submodules=check"]]
      -- What Git is told about submodules is asked the same way.
      _ <- fixtureGit sandbox path ["config", "diff.ignoreSubmodules", "all"]
      withSubmodule sandbox path >> moveSubmodule sandbox path
      hidden <- planOf =<< decideWith sandbox empty TrackedOnly path
      planLeftOut hidden @?= [LeftOut "sub" IgnoredSubmodule]
  , testGroup "no submodule"
      [ testCase (key ++ "=" ++ value) $ withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "repo"
          let path = repoPath repo
          withSubmodule sandbox path
          _ <- fixtureGit sandbox path ["push", "-q"]
          moveSubmodule sandbox path
          _ <- fixtureGit sandbox path ["config", key, value]
          submoduleRemote <- C.unpack <$> fixtureGit sandbox (path </> "sub") ["config", "remote.origin.url"]
          before <- remoteReferences sandbox submoduleRemote
          plan <- planFor sandbox TrackedOnly path
          planChanges plan @?= [Change "sub" Modified InIndex]
          outcome <- publishNow sandbox TrackedOnly path plan
          new <- fixtureGit sandbox path ["rev-parse", "HEAD"]
          remoteReferences sandbox submoduleRemote >>= (@?= before)
          case outcome of
            Published (Just commit) 0 | goes -> commit @?= new
            -- The commit id in place of a branch name already keeps Git from pushing the submodule, with a message
            -- nobody understands. That the push stopped at Git's check for unpublished submodule commits is the flag.
            NotPushed (Just commit) (PushFailed reason) (Right 1) | not goes -> do
              commit @?= new
              assertBool (show reason) ("The following submodule paths contain changes" `B.isInfixOf` reason)
            other -> assertFailure (show other)
          published <- Map.lookup "refs/heads/main" <$> remoteReferences sandbox (repoRemote repo)
          published @?= Just (if goes then new else planUpstreamCommit plan)
          -- The fixture could: the same push by name does move the submodule's remote where it is configured to.
          when (value `elem` ["on-demand", "only", "true"]) $ do
            _ <- fixtureGit sandbox path ["push", "-q", "origin", "HEAD:refs/heads/main"]
            moved <- remoteReferences sandbox submoduleRemote
            when (moved == before) $ assertFailure "the fixture never pushes its submodule"
      | (key, value, goes) <-
          [ ("push.recurseSubmodules", "on-demand", False), ("push.recurseSubmodules", "only", False)
          , ("push.recurseSubmodules", "check", False), ("submodule.recurse", "true", False)
          , ("push.recurseSubmodules", "no", True), ("submodule.recurse", "false", True) ] ]
  , testGroup "a push that fails keeps the commit and says how far ahead the branch is"
      [ testCase (name ++ (if fresh then ", a new commit" else ", existing commits")) $ withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "repo"
          let path = repoPath repo
          () <- obstruct sandbox repo
          write path "b" "two\n"
          when (not fresh) $ commitAll sandbox path "ahead"
          plan <- planFor sandbox TrackedOnly path
          before <- remoteReferences sandbox (repoRemote repo)
          outcome <- publishNow sandbox TrackedOnly path plan
          new <- fixtureGit sandbox path ["rev-parse", "HEAD"]
          when fresh $ committed sandbox path >>= (@?= [("b", Modified)])
          case outcome of
            NotPushed made (PushFailed reason) (Right 1) -> do
              made @?= (if fresh then Just new else Nothing)
              assertBool (show reason) (wanted `B.isInfixOf` reason)
            other -> assertFailure (show other)
          remoteReferences sandbox (repoRemote repo) >>= (@?= before)
      | (name, obstruct, wanted) <-
          [ ("the remote rejects", \_ repo -> writeHook (repoRemote repo) "pre-receive" ["echo not today >&2", "exit 1"], "not today")
          , ("the remote has moved on", \sandbox repo -> advanceRemote sandbox repo "theirs\n", "rejected") ]
      , fresh <- [True, False] ]
  , testCase "of two addresses the second rejects: not completed, although Git's local view is in sync" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let git = fixtureGit sandbox (repoPath repo)
      one <- bareRemote sandbox "one"
      two <- bareRemote sandbox "two"
      _ <- git ["config", "--add", "remote.origin.pushurl", one]
      _ <- git ["config", "--add", "remote.origin.pushurl", two]
      writeHook two "pre-receive" ["exit 1"]
      outcome <- dirty sandbox repo >>= publishNow sandbox TrackedOnly (repoPath repo)
      new <- git ["rev-parse", "HEAD"]
      case outcome of
        NotPushed made (PushFailed _) (Right 0) -> made @?= Just new
        other                                  -> assertFailure (show other)
      Map.lookup "refs/heads/main" <$> remoteReferences sandbox one >>= (@?= Just new)
      remoteReferences sandbox two >>= (@?= Map.empty)
  ]
