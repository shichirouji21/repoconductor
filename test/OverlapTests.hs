{-# LANGUAGE OverloadedStrings #-}

module OverlapTests (tests) where

import Control.Monad (forM_, void)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.Set as Set
import System.Directory (copyFile, createDirectoryIfMissing, doesPathExist, removeFile)
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Dashboard (RepoAction(..))
import Fixtures (withSubmodule)
import qualified GitBinding as Binding
import GitOverlap (Overlap, keys, receivers, recursive)
import Publish.Git (Git, forObservation, openGitIn)
import Publish.Model (Trouble)
import Sandbox
import Tags.Native (fingerprint)

success :: IO (Either Trouble a) -> IO a
success action = action >>= either (assertFailure . C.unpack) return

refuses :: IO (Either Trouble Overlap) -> Assertion
refuses action = action >>= either (assertBool "no cause for refusal" . not . B.null)
  (const (assertFailure "admitted an indeterminate overlap"))

observer :: Sandbox -> IO Git
observer box = do
  let environment = productEnvironment box
  requireSafeRepositories box environment (scanRoot box)
  success (openGitIn (sandboxRoot box </> "bin/git") environment) >>= forObservation

tests :: TestTree
tests = testGroup "local Git overlaps"
  [ testCase "the index reaches a linked child outside modules and rechecks even a same-store redirect" $
      withSandbox $ \box -> do
        parent <- repoPath <$> newRepo box "parent"
        child <- repoPath <$> newRepo box "separate"
        let link = "nested/name with spaces"
            work = parent </> link
            other = scanRoot box </> "sibling"
            git root = void . fixtureGit box root
        git child ["worktree", "add", "-q", "-b", "first", work]
        git child ["worktree", "add", "-q", "-b", "second", other]
        expected <- fingerprint (child </> ".git")
        how <- observer box
        let run action = success (recursive how parent action)
        -- No checkout recursion by default. A newly introduced gitlink
        -- can reach the unindexed checkout when the setting is enabled.
        keys <$> run (Switch "main") >>= (@?= Set.empty)
        git parent ["config", "submodule.recurse", "true"]
        forM_ [Pull, Switch "main"] $ \action ->
          keys <$> run action >>= (@?= Set.singleton expected)
        git parent ["config", "submodule.recurse", "false"]
        keys <$> run Pull >>= (@?= Set.empty)
        headId <- fixtureGit box work ["rev-parse", "HEAD"]
        git parent ["update-index", "--add", "--cacheinfo", "160000", C.unpack headId, link]
        before <- run Fetch
        keys before @?= Set.singleton expected
        keys <$> run Pull >>= (@?= Set.singleton expected)
        keys <$> run (Switch "main") >>= (@?= Set.empty)
        again <- run Fetch
        assertBool "unstable repeated membership" (before == again)
        copyFile (other </> ".git") (work </> ".git")
        redirected <- run Fetch
        keys redirected @?= keys before
        assertBool "a changed worktree retained its authorization" (before /= redirected)
  , testCase "nested and deinitialized modules keep their stores" $ withSandbox $ \box -> do
      parent <- repoPath <$> newRepo box "parent"
      withSubmodule box parent
      let child = parent </> "sub"
          deep = child </> "vendor" </> "deep"
      library <- newRepo box "external"
      _ <- fixtureGit box child ["submodule", "--quiet", "add", repoRemote library, "vendor/deep"]
      commitAll box child "nested gitlink"
      childStore <- Binding.store <$> success (Binding.snapshot child)
      deepStore <- Binding.store <$> success (Binding.snapshot deep)
      let expected = Set.fromList [childStore, deepStore]
      how <- observer box
      before <- success (recursive how parent Fetch)
      keys before @?= expected
      _ <- fixtureGit box parent ["submodule", "deinit", "-f", "--", "sub"]
      doesPathExist (child </> ".git") >>= (@?= False)
      after <- success (recursive how parent Fetch)
      keys after @?= expected
      assertBool "the removed checkout went unnoticed" (after /= before)
  , testCase "private modules of a linked worktree are checked and traversal stops at links" $ withSandbox $ \box -> do
      parent <- repoPath <$> newRepo box "parent"
      let linked = scanRoot box </> "linked"
      _ <- fixtureGit box parent ["worktree", "add", "-q", "-b", "side", linked]
      binding <- success (Binding.snapshot linked)
      let directory = Binding.adminPath binding </> "modules"
          stored = directory </> "space" </> "child"
      createDirectoryIfMissing True stored
      _ <- fixtureGit box stored ["init", "--bare", "-q"]
      how <- observer box
      expected <- fingerprint stored
      keys <$> success (recursive how linked Fetch) >>= (@?= Set.singleton expected)
      createSymbolicLink (parent </> ".git") (directory </> "ambiguous")
      refuses (recursive how linked Fetch)
  , testCase "truncated, malformed and escaping index replies never authorize a fetch" $ withSandbox $ \box -> do
      parent <- repoPath <$> newRepo box "parent"
      installGitWrapper box
        [ "if [ \"$1\" = ls-files ]; then"
        , "  : > \"$root/asked\"; cat \"$root/listing\"; exit 0; fi" ]
      how <- observer box
      let ask bytes = do
            B.writeFile (sandboxRoot box </> "listing") bytes
            answer <- recursive how parent Fetch
            removeFile (sandboxRoot box </> "asked")
            return answer
          header = "160000 " <> B.replicate 40 97 <> " 0\t"
      keys <$> success (ask (header <> "not\nhere\0")) >>= (@?= Set.empty)
      forM_ ["true", "-1", "NaN", "Infinity", "-Infinity", "\xff", B.replicate 1024 57,
             header, header <> "child", header <> "\0", header <> "../sibling\0",
             header <> "/outside\0", header <> "child\0\0"] $ \bytes -> refuses (ask bytes)
  , testCase "push destinations include all native spellings and follow changed aliases" $ withSandbox $ \box -> do
      sender <- repoPath <$> newRepo box "sender"
      direct <- repoPath <$> newRepo box "receiver name"
      other <- repoPath <$> newRepo box "other"
      let linked = scanRoot box </> "linked"
          alias = scanRoot box </> "alias"
          check = success . receivers sender
          keySet addresses = keys <$> check addresses
      _ <- fixtureGit box direct ["worktree", "add", "-q", "-b", "side", linked]
      createSymbolicLink linked alias
      actual <- fingerprint (direct </> ".git")
      independent <- fingerprint (other </> ".git")
      forM_ [ "../alias", "../linked", "../linked/.git", C.pack direct, C.pack (direct </> ".git")
            , "file://owner:synthetic@localhost" <> C.pack (scanRoot box) <> "/receiver%20name" ] $ \address ->
        keySet [address] >>= (@?= Set.singleton actual)
      let addresses = ["../alias", C.pack other, "host.invalid:path", "https://host.invalid/elsewhere"]
      before <- check addresses
      keys before @?= Set.fromList [actual, independent]
      removeFile alias
      createSymbolicLink other alias
      after <- check addresses
      keys after @?= Set.singleton independent
      assertBool "receiver retarget was not detected" (before /= after)
  , testCase "missing destinations, bare shorthand and indeterminate spellings differ" $ withSandbox $ \box -> do
      sender <- repoPath <$> newRepo box "sender"
      let base = scanRoot box </> "future"
          bare = base ++ ".git"
          lookupName = success (receivers sender ["../future"])
      absent <- lookupName
      keys absent @?= Set.empty
      createDirectoryIfMissing True bare
      _ <- fixtureGit box bare ["init", "--bare", "-q"]
      writeFile base "unrelated regular file"
      stored <- lookupName
      expected <- fingerprint bare
      keys stored @?= Set.singleton expected
      assertBool "appearance of a native receiver went unnoticed" (absent /= stored)
      removeFile base
      _ <- newRepo box "future"
      primary <- fingerprint (base </> ".git")
      keys <$> lookupName >>= (@?= Set.fromList [primary, expected])
      forM_ [[], [""], ["~user/repo"], ["file://missing-path"], ["file://localhost/a%00b"],
             ["file:///a%"], ["file:///a%ZZ"], ["../future\nextra"], ["../future\0"]] $ \addresses ->
        refuses (receivers sender addresses)
  ]
