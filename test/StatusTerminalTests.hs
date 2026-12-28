{-# LANGUAGE OverloadedStrings #-}

-- | The truth of the status through the whole program: what the final frame says, whom an action reaches, and what
-- happened in the repositories.
module StatusTerminalTests (statusTerminalTests, rowsOf) where

import Control.Monad (forM, forM_, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import System.Directory hiding (executable)
import System.FilePath (takeFileName, (</>))
import Fixtures
import Publish.Model (ChangeKind(..))
import Sandbox
import Terminal
import TerminalTests
import Test.Tasty hiding (after)
import Test.Tasty.HUnit

statusTerminalTests :: TestTree
statusTerminalTests = testGroup "truthful status" [stateTests, freshnessTests, scopeTests, ownPlaceTests, frameTests]

update :: Terminal -> IO ()
update terminal = send terminal "u" >> menu terminal

rowsOf :: Terminal -> IO [[ByteString]]
rowsOf terminal = map (drop 1) <$> (screen terminal >>= numberedRows)

namesOf :: Terminal -> IO [ByteString]
namesOf terminal = concatMap (take 1) <$> rowsOf terminal

-- | While the marker is there, the status of the repositories whose directory matches the pattern fails.
failingStatus :: Sandbox -> String -> IO FilePath
failingStatus sandbox directories = do
  installGitWrapper sandbox
    [ "case $PWD in " ++ directories ++ ") if [ \"$1\" = status ] && [ -f \"$root/status-fails\" ]; then"
    , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\"; echo 'fatal: status witness' >&2; exit 71; fi;; esac" ]
  return (sandboxRoot sandbox </> "status-fails")

-- | One repository in every state, by name, with the rest of its row.
everyState :: Sandbox -> IO [(ByteString, [ByteString])]
everyState sandbox = do
  let make name = repoPath <$> newRepo sandbox name
      git place = void . fixtureGit sandbox place
  _ <- make "synced"
  ahead <- make "ahead"
  write ahead "a" "ours\n" >> commitAll sandbox ahead "ours"
  behind <- newRepo sandbox "behind"
  advanceRemote sandbox behind "theirs\n" >> git (repoPath behind) ["fetch", "-q"]
  changed <- make "changed"
  write changed "a" "changed\n" >> write changed "new" "new\n"
  topic <- make "topic"
  git topic ["switch", "-q", "-c", "side"] >> write topic "a" "never pushed\n" >> commitAll sandbox topic "never pushed"
  gone <- make "gone"
  git gone ["update-ref", "-d", "refs/remotes/origin/main"]
  loose <- make "loose"
  git loose ["switch", "-q", "--detach"]
  tagged <- make "tagged"
  git tagged ["tag", "v1.2.0"] >> git tagged ["switch", "-q", "--detach"]
  merging <- diverged sandbox [] "merging"
  fixtureGitFails sandbox merging ["merge", "other"]
  picking <- diverged sandbox [] "picking"
  fixtureGitFails sandbox picking ["cherry-pick", "other~1"]
  git picking ["checkout", "-q", "HEAD", "--", "a"]
  let empty' = scanRoot sandbox </> "unborn"
  createDirectory empty' >> git empty' ["init", "-q"]
  return
    [ ("ahead", ["main", "ahead", "1"]), ("behind", ["main", "behind", "1"]), ("changed", ["main", "changed", "2"])
    , ("gone", ["main", "upstream", "?", "-", "-"]), ("loose", ["HEAD", "detached", "-", "-"])
    , ("merging", ["main", "merge,", "unmerged", "1", "2"]), ("picking", ["main", "cherry-pick"]), ("synced", ["main", "ok"])
    , ("tagged", ["v1.2.0", "at", "tag", "-", "-"]), ("topic", ["side", "no", "upstream", "-", "-"]), ("unborn", ["main", "no", "commit", "-", "-"]) ]

stateTests :: TestTree
stateTests = testGroup "states"
  [ testCase "every state has a row of its own, and Dirty hides only the one in order" $ withSandbox $ \sandbox -> do
      states <- everyState sandbox
      _ <- newRepo sandbox "broken"
      marker <- failingStatus sandbox "*/broken"
      writeFile marker ""
      let expected = sort (("broken", ["failed", "?", "?", "?", "err"]) : states)
          others = filter (/= "synced") (map fst expected)
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        rowsOf terminal >>= (@?= [name : rest | (name, rest) <- expected])
        settled terminal ["broken | Status | err", "fatal: status witness"]
        toggleDirty terminal
        namesOf terminal >>= (@?= others)
        forgetCalls sandbox
        filterBy terminal "b" "HEAD"
        namesOf terminal >>= (@?= ["loose"])
        clearFilters terminal >> toggleDirty terminal
        filterBy terminal "b" "!head"
        namesOf terminal >>= (@?= filter (/= "loose") others)
        clearFilters terminal
        filterBy terminal "b" "upstream"
        namesOf terminal >>= (@?= [])
        recordedCalls sandbox >>= (@?= [])
  , testCase "an upstream that cannot be compared is named in every locale, whatever the bytes of the branch" $
      forM_ ["C", "en_US.UTF-8"] $ \locale -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "repo"
        let path = repoPath repo
            name = "\xc3\xa4\xff"
        _ <- fixtureGit sandbox path ["refs", "migrate", "--ref-format=reftable"]
        commit <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        _ <- fixtureGitInput sandbox path ["update-ref", "--stdin", "-z"]
          ("update refs/heads/" <> name <> "\0" <> commit <> "\0\0symref-update HEAD\0refs/heads/" <> name <> "\0\0\0")
        B.appendFile (path </> ".git" </> "config") ("[branch \"" <> name <> "\"]\n\tremote = origin\n\tmerge = refs/heads/main\n")
        _ <- fixtureGit sandbox path ["config", "--replace-all", "remote.origin.fetch", "+refs/heads/other:refs/remotes/origin/other"]
        withProductOn sandbox [("LC_ALL", locale)] (scanRoot sandbox) [] $ \terminal -> do
          menu terminal
          row <- rowOf terminal "repo"
          drop 2 row @?= ["upstream", "?", "-", "-"]
  , testCase "changes that settings hide from Git's status are under Dirty, and an error of an action alone is not" $ withSandbox $ \sandbox -> do
      [quiet, whole, outer, _] <- mapM (newRepo sandbox) ["quiet", "whole", "outer", "synced"]
      forM_ [(quiet, "no"), (whole, "all")] $ \(repo, mode) -> do
        _ <- fixtureGit sandbox (repoPath repo) ["config", "status.showUntrackedFiles", mode]
        forM_ ["one", "two"] $ \name -> write (repoPath repo) ("dir/" ++ name) "new\n"
      withSubmodule sandbox (repoPath outer)
      _ <- fixtureGit sandbox (repoPath outer) ["push", "-q"]
      _ <- fixtureGit sandbox (repoPath outer) ["config", "submodule.sub.ignore", "all"]
      write (repoPath outer) "sub/a" "inside\n"
      forM_ [quiet, outer] $ \repo -> fixtureGit sandbox (repoPath repo) ["status", "--porcelain"] >>= (@?= "")
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        toggleDirty terminal
        rowsOf terminal >>= (@?= [["outer", "main", "changed", "1"], ["quiet", "main", "changed", "1"], ["whole", "main", "changed", "1"]])
        manualByMenu terminal "echo ran > ../../ran-$(basename \"$PWD\")"
        forM_ [("outer", True), ("quiet", True), ("whole", True), ("synced", False)] $ \(name, expected) ->
          doesFileExist (sandboxRoot sandbox </> "ran-" ++ name) >>= (@?= expected)
        clearFilters terminal >> filterBy terminal "n" "synced"
        manualByMenu terminal "echo 'fatal: only the action' >&2; exit 4"
        rowsOf terminal >>= (@?= [["synced", "main", "ok", "err"]])
        toggleDirty terminal
        rowsOf terminal >>= (@?= [])
        settled terminal ["synced | Manual | err", "fatal: only the action"]
  , testCase "what the row says does not decide what is published" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      write path "b" "ours\n" >> commitAll sandbox path "to publish"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        rowOf terminal "repo" >>= (@?= ["repo", "main", "ahead", "1"])
        fixtureGitFails sandbox path ["merge", "other"]
        before <- snapshot sandbox path
        preview <- ask terminal "message"
        about "repo" preview @?= ["refused: 2 paths with unresolved conflicts: a, b", "merge in progress (MERGE_HEAD)"]
        send terminal "y" >> menu terminal
        snapshot sandbox path >>= assertUnchanged "the refused repository" before
        rowOf terminal "repo" >>= (@?= ["repo", "main", "ahead", "1"])
        update terminal
        rowOf terminal "repo" >>= (@?= ["repo", "main", "merge,", "unmerged", "2,", "ahead", "1", "2"])
  ]

freshnessTests :: TestTree
freshnessTests = testGroup "freshness"
  [ testCase "without a startup refresh nothing is claimed and nothing is asked" $ withSandbox $ \sandbox -> do
      [synced, changed] <- mapM (newRepo sandbox) ["synced", "changed"]
      write (repoPath changed) "a" "changed\n"
      withProduct sandbox ["--no-startup-refresh"] $ \terminal -> do
        menu terminal
        rowsOf terminal >>= (@?= [["changed", "not", "read", "?", "?", "?"], ["synced", "not", "read", "?", "?", "?"]])
        toggleDirty terminal
        namesOf terminal >>= (@?= ["changed", "synced"])
        addDashboardTag terminal "work"
        recordedCalls sandbox >>= (@?= [])
        update terminal
        rowsOf terminal >>= (@?= [["changed", "main", "changed", "1", "work"]])
        refreshes sandbox >>= (@?= sort [repoPath synced, repoPath changed])
  , testCase "a failure before, after and again after a good reading, next to every kind of action result" $
      forM_ [([], ["ok"]), (["b", "new"], ["changed", "2"])] $ \(edited, good) -> withSandbox $ \sandbox -> do
        path <- repoPath <$> newRepo sandbox "repo"
        forM_ edited $ \name -> write path name "changed\n"
        marker <- failingStatus sandbox "*/repo"
        writeFile marker ""
        let stale = if null edited then ["main", "stale"] else ["main", "stale,", "changed", "2"]
        withProduct sandbox [] $ \terminal -> do
          let shows' more = rowOf terminal "repo" >>= (@?= "repo" : more)
              failedStatus = settled terminal ["repo | Status | err", "status witness"]
          menu terminal
          shows' ["failed", "?", "?", "?", "err"] >> failedStatus
          update terminal
          shows' ["failed", "?", "?", "?", "err"] >> failedStatus
          manualByMenu terminal "echo action went well"
          shows' ["failed", "?", "?", "?", "err"] >> failedStatus >> settled terminal ["Manual #1","1 succeeded"]
          let absent = assertBool "successful output leaked outside Journal" . not . B.isInfixOf "action went well"
          screen terminal >>= absent
          C.unlines <$> linesOfDetails terminal >>= absent
          C.unlines <$> linesOfJournal terminal >>= assertBool "missing successful output" . B.isInfixOf "stdout | action went well"
          send terminal "j" >> menu terminal
          removeFile marker
          update terminal
          shows' ("main" : good)
          writeFile marker ""
          manualByMenu terminal "echo action went wrong >&2; exit 5"
          shows' (stale ++ ["err"]) >> failedStatus >> settled terminal ["repo | Manual | err", "action went wrong"]
          -- What happened since is not mixed into the old reading.
          write path "c" "more\n" >> void (fixtureGit sandbox path ["switch", "-q", "-c", "elsewhere"])
          update terminal
          shows' (stale ++ ["err"]) >> failedStatus >> settled terminal ["repo | Manual | err", "action went wrong"]
          toggleDirty terminal
          shows' (stale ++ ["err"])
          filterBy terminal "b" "elsewhere"
          namesOf terminal >>= (@?= [])
          failedStatus >> settled terminal ["repo | Manual | err"]
          readDetails terminal ["repo | Status | err", "stderr | fatal: status witness", "repo | Manual | err", "Exited with status 5"]
          send terminal "d" >> menu terminal
          removeFile marker
          update terminal
          shows' (["elsewhere", "no", "upstream", "-", "-", C.pack (show (length edited + 1)), "err"])
          settled terminal ["repo | Manual | err"]
          frame <- screen terminal
          assertBool (C.unpack frame) (not ("Status | err" `B.isInfixOf` frame))
  , testCase "one warning that every status shares leaves no row current, and U writes to no index" $ withSandbox $ \sandbox -> do
      repos <- mapM (newRepo sandbox) ["alpha", "beta"]
      installGitWrapper sandbox
        [ "if [ \"$1\" = status ] && [ -f \"$root/warns\" ]; then echo 'warning: a setting of yours is deprecated' >&2; fi" ]
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        toggleDirty terminal
        namesOf terminal >>= (@?= [])
        forM_ repos $ \repo -> mapM_ (touch . (repoPath repo </>)) ["a", "b"]
        before <- mapM (snapshotWithGitDirectory sandbox . repoPath) repos
        writeFile (sandboxRoot sandbox </> "warns") ""
        update terminal
        rowsOf terminal >>= (@?= [["alpha", "main", "stale", "err"], ["beta", "main", "stale", "err"]])
        settled terminal ["alpha | Status | err", "beta | Status | err", "Status may be incomplete: Git wrote to stderr", "a setting of yours is deprecated"]
        removeFile (sandboxRoot sandbox </> "warns")
        update terminal
        namesOf terminal >>= (@?= [])
        after <- mapM (snapshotWithGitDirectory sandbox . repoPath) repos
        forM_ (zip before after) $ uncurry (assertUnchanged "a repository that was only looked at")
        -- The same files make Git alone write.
        forM_ repos $ \repo -> fixtureGit sandbox (repoPath repo) ["status"]
        written <- mapM (snapshotWithGitDirectory sandbox . repoPath) repos
        assertBool "the fixture would show a write" (all not (zipWith (==) after written))
  , testCase "U measures what the filters hide: a new change appears, and a hidden failure is reported" $ withSandbox $ \sandbox -> do
      repos <- mapM (newRepo sandbox) ["alpha", "beta", "gamma"]
      marker <- failingStatus sandbox "*/alpha"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        toggleDirty terminal
        namesOf terminal >>= (@?= [])
        write (repoPath (repos !! 1)) "a" "changed\n"
        forgetCalls sandbox
        update terminal
        rowsOf terminal >>= (@?= [["beta", "main", "changed", "1"]])
        refreshes sandbox >>= (@?= sort (map repoPath repos))
        filterBy terminal "n" "beta"
        writeFile marker ""
        forgetCalls sandbox
        update terminal
        rowsOf terminal >>= (@?= [["beta", "main", "changed", "1"]])
        settled terminal ["alpha | Status | err", "fatal: status witness"]
        refreshes sandbox >>= (@?= sort (map repoPath repos))
        fetched <- filter ((== ["fetch"]) . take 1 . callArguments) <$> recordedCalls sandbox
        fetched @?= []
        clearFilters terminal
        rowsOf terminal >>= (@?= [["alpha", "main", "stale", "err"], ["beta", "main", "changed", "1"], ["gamma", "main", "ok"]])
  ]

scopeTests :: TestTree
scopeTests = testGroup "scope"
  [ testCase "an action and its refresh reach what was selected, although the selection changes meanwhile" $ withSandbox $ \sandbox -> do
      repos@[one, two, three] <- mapM (newRepo sandbox) ["one", "two", "three"]
      forM_ repos $ \repo -> fixtureGit sandbox (repoPath repo) ["branch", "side"]
      forM_ [one, two] $ \repo -> write (repoPath repo) "new" "new\n"
      forM_ repos $ \repo -> advanceRemote sandbox repo "theirs\n"
      writeProgram (sandboxRoot sandbox </> "bin" </> "lazygit") ["#!/bin/sh", "pwd >> \"${0%/bin/*}/lazygit-ran\""]
      let chosen = sort (map repoPath [one, two])
          calling name = sort . map callDirectory . filter ((== [name]) . take 1 . callArguments) <$> recordedCalls sandbox
          reached = refreshes sandbox >>= (@?= chosen)
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        toggleDirty terminal
        namesOf terminal >>= (@?= ["one", "two"])
        hidden <- snapshotWithGitDirectory sandbox (repoPath three)
        remote <- fixtureGit sandbox (repoRemote three) ["for-each-ref"]
        let step action = forgetCalls sandbox >> action >> reached
        step (act terminal "f") >> calling "fetch" >>= (@?= chosen)
        rowsOf terminal >>= (@?= [["one", "main", "behind", "1", "1"], ["two", "main", "behind", "1", "1"]])
        step (act terminal "p") >> calling "pull" >>= (@?= chosen)
        forM_ [one, two] $ \repo -> B.readFile (repoPath repo </> "a") >>= (@?= "theirs\n")
        step (promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal)
        calling "switch" >>= (@?= chosen)
        -- A refusal by Git is followed by the same refresh.
        step (promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "missing\r" >> menu terminal)
        settled terminal ["one | Switch | err", "two | Switch | err"]
        step (act terminal "l")
        sort . lines <$> readFile (sandboxRoot sandbox </> "lazygit-ran") >>= (@?= chosen)
        -- Both leave the selection by this, and both are measured.
        step (manualByMenu terminal "rm new; git switch -q main; echo ran >> ../../manual-ran")
        namesOf terminal >>= (@?= [])
        length . lines <$> readFile (sandboxRoot sandbox </> "manual-ran") >>= (@?= 2)
        snapshotWithGitDirectory sandbox (repoPath three) >>= assertUnchanged "the repository that was not selected" hidden
        fixtureGit sandbox (repoRemote three) ["for-each-ref"] >>= (@?= remote)
        -- With nothing selected nothing runs.
        forgetCalls sandbox
        mapM_ (act terminal) ["f", "p", "l"]
        promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal
        manualByMenu terminal "echo ran >> ../../manual-ran"
        promptBy terminal [("a", "(C)ommit"), ("c", "Message:")] >> send terminal "message\r" >> menu terminal
        settled terminal ["no repository is shown.\nRepoConductor did not stage, commit or push."]
        recordedCalls sandbox >>= (@?= [])
        length . lines <$> readFile (sandboxRoot sandbox </> "manual-ran") >>= (@?= 2)
        length . lines <$> readFile (sandboxRoot sandbox </> "lazygit-ran") >>= (@?= 2)
  , testCase "a publication is followed by its candidates once it is confirmed, and by nothing before that" $ withSandbox $ \sandbox -> do
      [changed, skipped, hidden] <- mapM (newRepo sandbox) ["changed", "skipped", "hidden"]
      write (repoPath changed) "a" "changed\n"
      _ <- fixtureGit sandbox (repoPath skipped) ["switch", "-q", "-c", "side"]
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        toggleDirty terminal
        forgetCalls sandbox
        preview <- ask terminal "message"
        assertBool (show preview) (not (any ("hidden" `B.isInfixOf`) preview))
        send terminal "x" >> menu terminal
        refreshes sandbox >>= (@?= [])
        _ <- ask terminal "message"
        _ <- confirmed terminal
        refreshes sandbox >>= (@?= sort (map repoPath [changed, skipped]))
        assertPublished sandbox changed [("a", Modified)]
        namesOf terminal >>= (@?= ["skipped"])
        [] <- filter ((== repoPath hidden) . callDirectory) <$> recordedCalls sandbox
        return ()
  , testCase "the selection is named before the key that starts an action, and is what the action reaches" $
      forM_ [(40, 100), (12, 60), (11, 44)] $ \(height, width) -> forM_ [2, 14 :: Int] $ \many -> withSandbox $ \sandbox -> do
        repos <- forM [10 .. 9 + many] $ \number -> newRepo sandbox ("repo-" ++ show number)
        (first, second) <- case map repoPath repos of
          one : two : _ -> return (one, two)
          _ -> assertFailure "two repositories are needed"
        write first "a" "changed\n"
        _ <- fixtureGit sandbox second ["tag", "v1"] >> fixtureGit sandbox second ["switch", "-q", "--detach"]
        withProductWindow height width sandbox [] $ \terminal -> do
          let named fromDetails expected = do
                when fromDetails $ send terminal "d" >> waitFor terminal "Details 1/" >> waitKeyRead terminal
                send terminal "a" >> waitFor terminal "(M)anual" >> waitKeyRead terminal
                frame <- C.lines <$> screen terminal
                -- The last rows of the screen are what the terminal still shows.
                let visible = C.unwords (reverse (take height (reverse (concatMap (cut width) frame))))
                assertBool (C.unpack visible) (B.filter (/= 32) expected `B.isInfixOf` B.filter (/= 32) visible)
              cut size text = if B.length text <= size then [text] else B.take size text : cut size (B.drop size text)
              total = " of " <> C.pack (show many) <> " repositories."
          menu terminal
          named False ("Selected: " <> C.pack (show many) <> total)
          send terminal "x" >> menu terminal
          toggleDirty terminal
          offered <- B.isInfixOf "(D)etails" <$> screen terminal
          forM_ (False : [True | offered]) $ \fromDetails -> do
            named fromDetails ("Selected: 2" <> total <> "Dirty includes 1 without a current comparison.") >> forgetCalls sandbox
            send terminal "f" >> menu terminal
            sort . map callDirectory . filter ((== ["fetch"]) . callArguments) <$> recordedCalls sandbox >>= (@?= sort [first, second])
  ]

ownPlaceTests :: TestTree
ownPlaceTests = testGroup "own repository"
  [ testCase "a hollow directory reaches neither the repository above nor a report of its state" $ withSandbox $ \sandbox -> do
      outer <- newRepo sandbox "outer"
      _ <- fixtureGit sandbox (repoPath outer) ["branch", "side"]
      advanceRemote sandbox outer "theirs\n"
      let root = repoPath outer </> "below"
      createDirectoryIfMissing True (root </> "hollow" </> ".git")
      before <- snapshotWithGitDirectory sandbox (repoPath outer)
      withProductOn sandbox [] root [] $ \terminal -> do
        menu terminal
        rowOf terminal "hollow" >>= (@?= ["hollow", "failed", "?", "?", "?", "err"])
        settled terminal ["hollow | Status location | err", "Not a repository of its own"]
        forM_ ["f", "p"] $ \key -> act terminal key >> settled terminal ["Not started.", "Not a repository of its own"]
        promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal
        settled terminal ["hollow | Switch | err", "Not started."]
        frame <- screen terminal
        assertBool (C.unpack frame) (not ("withheld" `B.isInfixOf` frame))
        moving sandbox
      snapshotWithGitDirectory sandbox (repoPath outer) >>= assertUnchanged "the repository above" before
  , testCase "a variable that names another repository moves neither the reading nor Fetch, Pull and Switch" $ withSandbox $ \sandbox -> do
      [here, there] <- mapM (newRepo sandbox) ["here", "there"]
      forM_ [here, there] $ \repo -> fixtureGit sandbox (repoPath repo) ["branch", "side"] >> advanceRemote sandbox repo "theirs\n"
      write (repoPath there) "b" "changed\n"
      before <- snapshotWithGitDirectory sandbox (repoPath there)
      withProductOn sandbox [("GIT_DIR", repoPath there </> ".git"), ("GIT_WORK_TREE", repoPath there)] (scanRoot sandbox) [] $ \terminal -> do
        menu terminal
        filterBy terminal "n" "!there"
        rowOf terminal "here" >>= (@?= ["here", "main", "ok"])
        act terminal "f" >> rowOf terminal "here" >>= (@?= ["here", "main", "behind", "1"])
        act terminal "p" >> rowOf terminal "here" >>= (@?= ["here", "main", "ok"])
        promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal
        rowOf terminal "here" >>= (@?= ["here", "side", "no", "upstream", "-", "-"])
      snapshotWithGitDirectory sandbox (repoPath there) >>= assertUnchanged "the repository that the variable names" before
  , testCase "without Git's list of variables nothing is read, started or published" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "a" "changed\n"
      _ <- fixtureGit sandbox (repoPath repo) ["branch", "side"]
      advanceRemote sandbox repo "theirs\n"
      installGitWrapper sandbox
        [ "if [ \"$2\" = --local-env-vars ] && [ -f \"$root/cut-list\" ]; then"
        , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\"; echo GIT_DIR; exit 0; fi" ]
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        writeFile (sandboxRoot sandbox </> "cut-list") ""
        before <- snapshotWithGitDirectory sandbox (repoPath repo)
        forgetCalls sandbox
        update terminal
        rowOf terminal "repo" >>= (@?= ["repo", "main", "stale,", "changed", "1", "err"])
        settled terminal ["repo | Status | err", "invalid list of its variables"]
        forM_ ["f", "p"] $ \key -> act terminal key >> settled terminal ["repo | " <> (if key == "f" then "Fetch" else "Pull") <> " | err", "Not started."]
        promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal
        settled terminal ["repo | Switch | err", "Not started."]
        promptBy terminal [("a", "(C)ommit"), ("c", "Message:")] >> send terminal "message\r" >> menu terminal
        settled terminal ["Git cannot be used.\nRepoConductor did not stage, commit or push.", "invalid list of its variables"]
        made <- map callArguments <$> recordedCalls sandbox
        assertBool (show made) (not (null made) && all (== ["rev-parse", "--local-env-vars"]) made)
        snapshotWithGitDirectory sandbox (repoPath repo) >>= assertUnchanged "the repository" before
        removeFile (sandboxRoot sandbox </> "cut-list")
        update terminal
        rowOf terminal "repo" >>= (@?= ["repo", "main", "changed", "1", "err"])
  , testCase "with a working tree elsewhere only Fetch goes on" $ withSandbox $ \sandbox -> do
      [repo, other] <- mapM (newRepo sandbox) ["repo", "zone"]
      advanceRemote sandbox repo "theirs\n"
      _ <- fixtureGit sandbox (repoPath repo) ["branch", "side"]
      _ <- fixtureGit sandbox (repoPath repo) ["config", "core.worktree", repoPath other]
      elsewhere <- snapshotWithGitDirectory sandbox (repoPath other)
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        filterBy terminal "n" "repo"
        rowOf terminal "repo" >>= (@?= ["repo", "failed", "?", "?", "?", "err"])
        act terminal "f"
        settled terminal ["repo | Fetch", "repo | Status location | err"]
        theirs <- fixtureGit sandbox (repoRemote repo) ["rev-parse", "main"]
        fixtureGit sandbox (repoPath repo) ["rev-parse", "origin/main"] >>= (@?= theirs)
        before <- fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD", "--symbolic-full-name", "HEAD"]
        forgetCalls sandbox
        act terminal "p" >> settled terminal ["repo | Pull | err", "Not started.", "does not use this directory"]
        promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal
        settled terminal ["repo | Switch | err", "Not started."]
        moving sandbox
        fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD", "--symbolic-full-name", "HEAD"] >>= (@?= before)
      snapshotWithGitDirectory sandbox (repoPath other) >>= assertUnchanged "the other working tree" elsewhere
  , testCase "a bare .git is fetched and nothing else, and a linked worktree next to it is worked on" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "seed"
      let hub = scanRoot sandbox </> "hub"
          linked = scanRoot sandbox </> "linked"
          git = void . fixtureGit sandbox hub
      createDirectory hub
      _ <- fixtureGit sandbox (scanRoot sandbox) ["clone", "-q", "--bare", repoRemote repo, hub </> ".git"]
      git ["config", "remote.origin.fetch", "+refs/heads/*:refs/remotes/origin/*"] >> git ["fetch", "-q"]
      git ["worktree", "add", "-q", "--track", "-b", "topic", linked, "origin/main"] >> git ["branch", "side", "main"]
      advanceRemote sandbox repo "theirs\n"
      theirs <- fixtureGit sandbox (repoRemote repo) ["rev-parse", "main"]
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        filterBy terminal "n" "hub"
        rowOf terminal "hub" >>= (@?= ["hub", "failed", "?", "?", "?", "err"])
        forgetCalls sandbox
        act terminal "p" >> settled terminal ["hub | Pull | err", "Not started.", "does not use this directory"]
        moving sandbox
        act terminal "f"
        fixtureGit sandbox hub ["rev-parse", "origin/main"] >>= (@?= theirs)
        clearFilters terminal >> filterBy terminal "n" "linked"
        update terminal
        rowOf terminal "linked" >>= (@?= ["linked", "topic", "behind", "1"])
        act terminal "p" >> rowOf terminal "linked" >>= (@?= ["linked", "topic", "ok"])
        promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal
        fixtureGit sandbox linked ["symbolic-ref", "HEAD"] >>= (@?= "refs/heads/side")
  , testCase "a refusal by Git's check of the owner stands, and nothing of the repository runs" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      advanceRemote sandbox repo "theirs\n"
      _ <- fixtureGit sandbox (repoPath repo) ["branch", "side"]
      forM_ ["post-checkout", "post-merge", "reference-transaction"] $ \name -> writeHook (repoPath repo </> ".git") name []
      let ran = doesFileExist (repoPath repo </> ".git" </> "hook-ran")
          walk terminal = do
            act terminal "f" >> act terminal "p"
            promptBy terminal [("a", "(S)witch"), ("s", "Branch:")] >> send terminal "side\r" >> menu terminal
      before <- snapshotWithGitDirectory sandbox (repoPath repo)
      withProductOn sandbox [("GIT_TEST_ASSUME_DIFFERENT_OWNER", "1")] (scanRoot sandbox) [] $ \terminal -> do
        menu terminal
        rowOf terminal "repo" >>= (@?= ["repo", "failed", "?", "?", "?", "err"])
        walk terminal
        settled terminal ["repo | Switch | err", "Not started.", "dubious ownership"]
        moving sandbox
      ran >>= (@?= False)
      snapshotWithGitDirectory sandbox (repoPath repo) >>= assertUnchanged "the refused repository" before
      withProduct sandbox [] $ \terminal -> menu terminal >> walk terminal
      ran >>= (@?= True)
      fixtureGit sandbox (repoPath repo) ["symbolic-ref", "HEAD"] >>= (@?= "refs/heads/side")
  ]
  where
    moving sandbox = do
      calls <- map callArguments <$> recordedCalls sandbox
      filter ((`elem` [["fetch"], ["pull"], ["switch"]]) . take 1) calls @?= []

frameTests :: TestTree
frameTests = testGroup "frames"
  [ testCase "in a small terminal no state reads ok by being cut, and Details has it whole" $ withSandbox $ \sandbox -> do
      states <- everyState sandbox
      forM_ [(24, 80), (20, 60), (14, 44), (12, 30)] $ \(height, width) ->
        withProductWindow height width sandbox [] $ \terminal -> do
          menu terminal
          frame <- screen terminal
          assertBool (C.unpack frame) (screenLineCount width frame < height)
          forM_ (C.lines frame) $ \line' -> when ("ok" `elem` C.words line') $
            assertBool (C.unpack line') (any (`B.isPrefixOf` line') ["8 synced", "8  synced", "8 syn"])
          -- Every frame offers the same navigation, even without clipping.
          "(D)etails" `B.isInfixOf` frame @?= True
          when (width < 60) $ do
            details <- B.concat <$> linesOfDetails terminal
            forM_ (map fst states) $ \name -> assertBool (C.unpack name) (name `B.isInfixOf` details)
            assertBool (C.unpack details) ("merge in progress, 1 unmerged, 0 ahead, 0 behind, 2 changed" `B.isInfixOf` details)
  , testCase "equal names, long paths and odd bytes keep their status beside a reference" $ withSandbox $ \sandbox -> do
      let deep = replicate 60 'd'
      places <- mapM (newRepo sandbox) ["left/project", deep ++ "/project", "odd \ESC[2J name"]
      write (repoPath (places !! 1)) "a" "changed\n"
      withProductWindow 16 70 sandbox [] $ \terminal -> do
        menu terminal
        table <- screen terminal >>= numberedRows
        let ending count row = reverse (take count (reverse row))
        [ending 3 row | row <- table, take 2 row == ["1", "project"]] @?= [["main", "changed", "1"]]
        [ending 2 row | row <- table, take 2 row == ["2", "project"]] @?= [["main", "ok"]]
        length table @?= 3
        details <- B.concat <$> linesOfDetails terminal
        assertBool (C.unpack details) (all (`B.isInfixOf` details)
          ["[#1] " <> C.pack deep <> "/project", "[#2] left/project", "Status 0 ahead, 0 behind, 1 changed", "Status ok: 0 ahead, 0 behind, no local changes"])
        raw <- transcript terminal
        assertBool "the name acted on the terminal" (not ("\ESC[2J name" `B.isInfixOf` raw))
  , testCase "while it works, a row shows the job beside the last reading, and early keys do nothing" $ withSandbox $ \sandbox -> do
      [one, _] <- mapM (newRepo sandbox) ["one", "two"]
      withProduct sandbox ["--jobs", "1"] $ \terminal -> do
        menu terminal
        write (repoPath one) "a" "changed\n"
        holdCommand sandbox "status"
        send terminal "u"
        [held] <- waitHeld sandbox "status" 1
        waitForAll terminal ["Refreshing ...", "wait", "run"]
        quietFor terminal 250
        -- A frame of a running pass has its title above the table.
        numbered <- screen terminal >>= numberedRows
        map (take 2) numbered @?= [["1","one"],["2","two"]]
        let live = map (drop 1) numbered
        sort (map (drop 1) live) @?= [["main", "ok", "run"], ["main", "ok", "wait"]]
        assertBool (show live) ([C.pack (takeFileName held), "main", "ok", "run"] `elem` live)
        send terminal "aq"
        stillHeld sandbox "status"
        releaseCommand sandbox "status"
        menu terminal
        rowsOf terminal >>= (@?= [["one", "main", "changed", "1"], ["two", "main", "ok"]])
        takesKeys terminal
  ]
