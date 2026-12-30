{-# LANGUAGE OverloadedStrings #-}

-- | Which changes the evidence of a job notices. Each case makes one change that no Git call of the product reports,
-- and pairs it with one that has nothing to do with the job.
module EvidenceTests (tests) where

import Control.Monad (forM_, void, when)
import qualified Data.ByteString.Char8 as C
import Data.Either (isLeft)
import Data.List (isSuffixOf)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import qualified Exclusions as X
import GitBinding (snapshot)
import GitEvidence
import System.Posix.Files (createSymbolicLink)
import Publish.Git (Git, NoGit(..), acquire, exclusions, forObservation, openGitIn)
import Publish.Model (Trouble)
import Sandbox hiding (holds, snapshot)

success :: IO (Either Trouble a) -> IO a
success action = action >>= either (assertFailure . C.unpack) return

-- The files of the user and the system lie in the sandbox, under the names that Git gives them.
ownFiles :: Sandbox -> [(String, String)]
ownFiles box = ("GIT_CONFIG_SYSTEM", sandboxRoot box </> "system") :
  filter ((`notElem` ["GIT_CONFIG_GLOBAL", "GIT_CONFIG_NOSYSTEM"]) . fst) (productEnvironment box)

open :: Sandbox -> [(String, String)] -> IO Git
open box environment = do
  requireSafeRepositories box (productEnvironment box) (scanRoot box)
  success (openGitIn (sandboxRoot box </> "bin/git") environment) >>= forObservation

gathered :: Git -> FilePath -> IO (Either Trouble Evidence)
gathered how path = do
  binding <- success (snapshot (exclusions how) path)
  gather how path binding ["refs/heads/main", "refs/remotes/origin/main"]

everything :: [Part]
everything = [minBound ..]

-- | The change is noticed in this part and in no other.
noticed :: String -> Part -> Evidence -> IO () -> Assertion
noticed label part evidence change = do
  success (holds everything evidence)
  change
  forM_ everything $ \other -> do
    result <- holds [other] evidence
    assertEqual (label ++ " in " ++ show other) (other == part) (isLeft result)

tests :: TestTree
tests = testGroup "local Git evidence"
  [ testCase "changing only scope stops reads before and after a write, including symbolic references" $
      withSandbox $ \box -> do
        path <- repoPath <$> newRepo box "one"
        let rule = home box </> "future"
            store = path </> ".git"
            refs = store </> "refs/heads"
        void (fixtureGit box path ["symbolic-ref","refs/heads/alias","refs/heads/main"])
        rules <- X.validate [rule]
        requireSafeRepositories box (productEnvironment box) path
        how <- success (either (Left . noGitReason) Right <$> acquire rules (sandboxRoot box </> "bin/git") (productEnvironment box)) >>= forObservation
        binding <- success (snapshot rules path)
        let check = gather how path binding ["refs/heads/alias"]
        evidence <- success check
        success (holds everything evidence)
        createSymbolicLink refs rule
        holds [References] evidence >>= assertBool "held ignored refs" . isLeft
        wrote [References] evidence >>= assertBool "renewed ignored refs" . isLeft
        check >>= assertBool "gathered ignored refs" . isLeft
        removeFile rule
        success (holds everything evidence)
        void (success (wrote [References] evidence))
  , testCase "every file that settings can come from counts, also before it exists" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      let git = void . fixtureGit box path
          own = path </> ".git"
          at place = writeFile place "[some]\n\tvalue = changed\n"
      createDirectoryIfMissing True (home box </> ".config/git")
      git ["config", "include.path", "here"]
      writeFile (own </> "here") "[include]\n\tpath = nested\n\tpath = ~/personal\n[includeIf \"onbranch:other\"]\n\tpath = conditional\n"
      git ["config", "--add", "include.path", ":(optional)later"]
      how <- open box (ownFiles box)
      forM_ [ own </> "config", own </> "config.worktree", own </> "here", own </> "nested", own </> "later", own </> "conditional"
            , home box </> "personal", home box </> ".gitconfig", home box </> ".config/git/config", sandboxRoot box </> "system" ] $ \file -> do
        evidence <- success (gathered how path)
        writeFile (own </> "unrelated") "x"
        there <- doesFileExist file
        noticed file Settings evidence (if there then appendFile file "[some]\n\tvalue = x\n" else at file)
  , testCase "a disabled personal file is a constant" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      how <- open box (("GIT_CONFIG_GLOBAL", "/dev/null") : filter ((/= "GIT_CONFIG_GLOBAL") . fst) (productEnvironment box))
      evidence <- success (gathered how path)
      writeFile "/dev/null" "touched"
      success (holds everything evidence)
  , testCase "the system's file counts while it is missing or empty, with a Git of either age" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      installGitWrapper box
        [ "if [ \"$1\" = var ] && [ -f \"$root/older\" ]; then : > \"$root/asked\"; echo 'usage: git var (-l | <variable>)' >&2; exit 129; fi" ]
      how <- open box (ownFiles box)
      let system = sandboxRoot box </> "system"
      forM_ [False, True] $ \older -> do
        when older $ writeFile (sandboxRoot box </> "older") ""
        forM_ [Nothing, Just "", Just "[some]\n\tvalue = x\n"] $ \contents -> do
          there <- doesFileExist system
          when there (removeFile system)
          mapM_ (writeFile system) contents
          evidence <- success (gathered how path)
          noticed ("system " ++ show (older, contents)) Settings evidence (writeFile system "[url \"x\"]\n\tinsteadOf = y\n")
      doesFileExist (sandboxRoot box </> "asked") >>= (@?= True)
  , testCase "no answer about the system's file is not taken for its absence" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      installGitWrapper box
        [ "case \"$1 $2\" in"
        , "  'var GIT_CONFIG_SYSTEM') cat \"$root/reply\"; cat \"$root/words\" >&2; exit \"$(cat \"$root/code\")\";;"
        , "  'config --system') exit 1;; esac" ]
      let answers environment reply errors code = do
            forM_ [("reply", reply), ("words", errors), ("code", show (code :: Int))] $ \(name, text) ->
              writeFile (sandboxRoot box </> name) text
            how <- open box environment
            gathered how path
      -- Switched off, and Git says so.
      void (success (answers (productEnvironment box) "" "" 1))
      forM_ [ ("", "", 1), ("", "", 0), ("/etc/gitconfig", "", 0), ("\n", "", 0), ("/etc/gitconfig\n", "", 1), ("", "fatal: x\n", 128)
            , ("", "usage: git var\n", 129), ("/etc/gitconfig\n", "usage: git var\n", 129) ] $ \(reply, errors, code) ->
        answers (ownFiles box) reply errors code >>= assertBool ("accepted " ++ show (reply, errors, code)) . isLeft
      forM_ [("", "fatal: x\n", 1), ("/x\n", "", 1)] $ \(reply, errors, code) ->
        answers (productEnvironment box) reply errors code >>= assertBool ("accepted " ++ show (reply, errors, code)) . isLeft
  , testCase "the place of an optional include does not depend on the user's own settings" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      let git = void . fixtureGit box path
      git ["config", "repoconductor.path", "/elsewhere"]
      git ["config", "include.path", "%(prefix)/no-such-file-of-repoconductor"]
      git ["config", "--add", "include.path", ":(optional)~/later"]
      installGitWrapper box
        [ "case \"$*\" in *'--get repoconductor.path') \"$root/bin/git-recorder\" \"$@\" | tee \"$root/place\"; exit 0;; esac" ]
      how <- open box (ownFiles box)
      evidence <- success (gathered how path)
      place <- readFile (sandboxRoot box </> "place")
      assertBool place ("/no-such-file-of-repoconductor\n" `isSuffixOf` place)
      noticed "optional" Settings evidence (writeFile (home box </> "later") "[some]\n\tvalue = x\n")
  , testCase "settings that come in while the files are being named are refused" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      installGitWrapper box
        [ "if [ \"$1 $2\" = 'config --list' ] && [ ! -f \"$root/once\" ]; then"
        , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
        , "  : > \"$root/once\"; \"$root/bin/real-git\" config include.path other; exit 0; fi" ]
      how <- open box (productEnvironment box)
      gathered how path >>= assertBool "accepted a list that was already old" . isLeft
      doesFileExist (sandboxRoot box </> "once") >>= (@?= True)
      void (success (gathered how path))
  , testCase "an unusable list of settings never counts as no settings, and shows none of them" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      installGitWrapper box ["if [ \"$1 $2\" = 'config --list' ]; then cat \"$root/reply\"; exit \"$(cat \"$root/code\")\"; fi"]
      how <- open box (productEnvironment box)
      forM_ [ ("file:x\0secret.key\nPRIVATE", 0), ("file:x\0secret.key\nPRIVATE\0file:y\0", 0), ("blob:x\0secret.key\nPRIVATE\0", 0)
            , ("file:\0secret.key\nPRIVATE\0", 0), ("file:x\0PRIVATE\0", 0), ("file:x\0secret.key\nPRIVATE\0", 1 :: Int) ] $ \(reply, code) -> do
        C.writeFile (sandboxRoot box </> "reply") reply
        writeFile (sandboxRoot box </> "code") (show code)
        result <- gathered how path
        case result of
          Left why -> assertBool (C.unpack why) (not ("PRIVATE" `C.isInfixOf` why) && not ("secret" `C.isInfixOf` why))
          Right _ -> assertFailure ("accepted " ++ show reply)
  , testCase "the branch and its upstream count in each form of storage, other branches do not" $
      forM_ [False, True] $ \linkedTree -> forM_ ["loose", "packed", "reftable", "symbolic"] $ \storage -> withSandbox $ \box -> do
        source <- repoPath <$> newRepo box "one"
        let git place = void . fixtureGit box place
            path = if linkedTree then scanRoot box </> "linked" else source
            label = storage ++ (if linkedTree then " linked" else "")
            forward ref = git path ["update-ref", ref, "refs/heads/other"]
        -- Before the worktree is added, because Git does not convert a repository that has some.
        when (storage == "reftable") $ git source ["refs", "migrate", "--ref-format=reftable"]
        git source ["checkout", "-q", "-b", "other"]
        write source "a" "elsewhere\n"
        commitAll box source "elsewhere"
        if linkedTree then git source ["worktree", "add", "-q", path, "main"] else git source ["checkout", "-q", "main"]
        case storage of
          "packed" -> git path ["pack-refs", "--all"]
          "symbolic" -> git path ["branch", "real"] >> git path ["symbolic-ref", "refs/heads/main", "refs/heads/real"]
          _ -> return ()
        format <- fixtureGit box path ["rev-parse", "--show-ref-format"]
        format @?= (if storage == "reftable" then "reftable" else "files")
        how <- open box (productEnvironment box)
        when (storage /= "reftable") $ do
          evidence <- success (gathered how path)
          git path ["update-ref", "refs/heads/unrelated", "refs/heads/main"]
          success (holds everything evidence)
        forM_ ["refs/heads/main", "refs/remotes/origin/main"] $ \ref -> do
          evidence <- success (gathered how path)
          noticed (label ++ " " ++ ref) References evidence (forward ref)
        gone <- success (gathered how path)
        noticed (label ++ " upstream removed") References gone (git path ["update-ref", "-d", "refs/remotes/origin/main"])
  , testCase "another branch, an operation in progress and the index are told apart" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      let git = void . fixtureGit box path
      git ["branch", "side"]
      how <- open box (productEnvironment box)
      let look = success (gathered how path)
      look >>= \e -> noticed "branch" Checkout e (git ["symbolic-ref", "HEAD", "refs/heads/side"])
      git ["symbolic-ref", "HEAD", "refs/heads/main"]
      look >>= \e -> noticed "merge" Checkout e (C.writeFile (path </> ".git/MERGE_HEAD") "")
      write path "new" "x\n"
      look >>= \e -> noticed "index" Index e (git ["add", "new"])
  , testCase "an own write renews only what it wrote" $ withSandbox $ \box -> do
      path <- repoPath <$> newRepo box "one"
      let git = void . fixtureGit box path
          commit = write path "a" "edit\n" >> git ["commit", "-qam", "own"]
      git ["branch", "side"]
      how <- open box (productEnvironment box)
      let look = success (gathered how path)
      before <- look
      commit
      after <- success (wrote [Index, References] before)
      success (holds everything after)
      holds [References] before >>= assertBool "the old evidence still held" . isLeft
      noticed "a later commit" References after (git ["update-ref", "refs/heads/main", "HEAD~1"])
      during <- look
      git ["symbolic-ref", "HEAD", "refs/heads/side"]
      wrote [Index, References] during >>= assertBool "an own write covered another branch" . isLeft
      git ["symbolic-ref", "HEAD", "refs/heads/main"]
      replaced <- look
      -- The same bytes in another file are another file.
      let config = path </> ".git/config"
      C.readFile config >>= C.writeFile (config ++ ".new")
      noticed "settings replaced" Settings replaced (removeFile config >> renameFile (config ++ ".new") config)
  ]
