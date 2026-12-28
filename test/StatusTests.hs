{-# LANGUAGE OverloadedStrings #-}

-- | What the dashboard says about a repository, measured on real ones.
module StatusTests (statusTests) where

import Control.Monad (forM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (isInfixOf, isPrefixOf, nub)
import qualified Data.Map.Strict as Map
import System.Directory
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink, setFileMode)
import Dashboard (Report(..), ReportResult(..))
import Fixtures
import Measure
import Publish.Git hiding (git)
import Publish.Model
import Publish.Parse (Summary(..), parseStatus, parseStatusSummary)
import Publish.Text (Charset(..))
import Purity
import Reading
import Sandbox
import Test.Tasty hiding (after)
import Test.Tasty.HUnit
import Types

-- ---------------------------------------------------------------------------
-- Pure rules

synced :: Reading
synced = Reading (BornBranch "main" (Compared (Distance 0 0))) 0 0 []

-- | One reading of every kind that is not in order, each with one reason only.
deviating :: [(String, Reading)]
deviating =
  [ ("ahead", at (Compared (Distance 1 0))), ("behind", at (Compared (Distance 0 1))), ("diverged", at (Compared (Distance 1 1)))
  , ("no upstream", at NoUpstreamSet), ("upstream ?", at CannotCompare), ("no commit", synced { readingHead = UnbornBranch "main" })
  , ("at tag", synced { readingHead = DetachedHead (Just "v1") }), ("detached", synced { readingHead = DetachedHead Nothing })
  , ("changed", synced { readingChanged = 1 }), ("unmerged 1", synced { readingChanged = 1, readingUnmerged = 1 }) ]
  ++ [ (name, synced { readingOperations = [InProgress kind marker] })
     | (name, kind, marker) <- [ ("merge", Merge, "MERGE_HEAD"), ("cherry-pick", CherryPick, "CHERRY_PICK_HEAD"), ("revert", Revert, "REVERT_HEAD")
         , ("rebase", Rebase, "rebase-merge"), ("am", ApplyPatches, "rebase-apply"), ("rebase/am", RebaseOrApplyPatches, "rebase-apply")
         , ("sequencer", Sequence, "sequencer"), ("bisect", Bisect, "BISECT_LOG") ] ]
  where at comparison = synced { readingHead = BornBranch "main" comparison }

readingTests :: TestTree
readingTests = testGroup "rules"
  [ testCase "only a current, clean branch in sync is ok, and every state has a label of its own" $ do
      let states = ("ok", Current synced) : ("not read", NotRead) : ("failed", NeverRead) : ("stale", Stale synced)
            : [(name, Current reading) | (name, reading) <- deviating]
      [name | (name, state) <- states, measuredOk state] @?= ["ok"]
      map (statusLabel 40 . snd) states @?= map (flip (,) True . fst) states
      length (nub (map (statusDetail . snd) states)) @?= length states
      forM_ deviating $ \(name, reading) -> do
        measuredOk (Stale reading) @?= False
        statusLabel 40 (Stale reading) @?= ("stale, " ++ name, True)
  , testCase "a failure keeps the last reading as a whole and marks it, and a success replaces it" $ do
      let changed = synced { readingHead = BornBranch "other" (Compared (Distance 2 3)), readingChanged = 4 }
      forM_ [NotRead, NeverRead, Current synced, Stale synced] $ \before -> settle (Just changed) before @?= Current changed
      map (settle Nothing) [NotRead, NeverRead, Current synced, Stale synced, Current changed]
        @?= [NeverRead, NeverRead, Stale synced, Stale synced, Stale changed]
      settle Nothing (settle Nothing (Current changed)) @?= Stale changed
  , testCase "a number is shown only where there is one" $ do
      let cells state = map showCount [behindCell state, aheadCell state, changedCell state]
          head' state = synced { readingHead = state, readingChanged = 5 }
      map cells [NotRead, NeverRead] @?= [["?", "?", "?"], ["?", "?", "?"]]
      cells (Current synced) @?= ["", "", ""]
      cells (Current (head' (BornBranch "main" (Compared (Distance 2 3))))) @?= ["3", "2", "5"]
      cells (Stale (head' (BornBranch "main" (Compared (Distance 2 3))))) @?= ["3", "2", "5"]
      forM_ [BornBranch "main" NoUpstreamSet, BornBranch "main" CannotCompare, UnbornBranch "main", DetachedHead Nothing, DetachedHead (Just "v1")] $ \state ->
        cells (Current (head' state)) @?= ["-", "-", "5"]
  , testCase "a shortened label says so and never reads ok" $ do
      let busy = Reading (BornBranch "main" NoUpstreamSet) 3 2 [InProgress CherryPick "CHERRY_PICK_HEAD", InProgress Rebase "rebase-merge"]
      statusLabel 60 (Current busy) @?= ("rebase, cherry-pick, unmerged 2, no upstream", True)
      statusLabel 24 (Current busy) @?= ("rebase, cherry-pick...", False)
      statusLabel 11 (Current busy) @?= ("rebase...", False)
      statusDetail (Current busy) @?= "rebase in progress, cherry-pick in progress, 2 unmerged, no upstream configured, 3 changed"
      forM_ (Stale synced : NotRead : NeverRead : map (Current . snd) deviating ++ map (Stale . snd) deviating) $ \state ->
        forM_ [0 .. 30] $ \room -> do
          let shown = tableRow room state
          assertBool shown (not ("ok" `isPrefixOf` shown))
  , testCase "Dirty is everything but ok, within the other filters" $ do
      let repos = Map.fromList [("/r/" ++ map dashed name, status (Current reading)) | (name, reading) <- ("ok", synced) : deviating]
            `Map.union` Map.fromList [("/r/unread", status NotRead), ("/r/failed", status NeverRead), ("/r/stale", status (Stale synced))]
          dashed char = if char `elem` (" /" :: String) then '-' else char
          status observation = RepoStatus observation [] Nothing Nothing JobIdle
          dirty = RepoFilters True "" "" ""
          names filters = Map.keys (filterMap repos filters)
      names dirty @?= filter (/= "/r/ok") (Map.keys repos)
      names dirty { filterName = "!stale !failed a" } @?= filter (\name -> 'a' `elem` drop 3 name && name `notElem` ["/r/stale", "/r/failed"]) (names dirty)
      -- An error of an action alone changes nothing here.
      Map.keys (filterMap (Map.map (\row -> row { statusJob = JobErr "Pull" }) repos) dirty) @?= names dirty
      selectionLine repos dirty @?= "Selected: " ++ show (length (names dirty)) ++ " of " ++ show (Map.size repos)
        ++ " repositories. Dirty includes 8 without a current comparison."
      selectionLine repos dirty { filterName = "ahead" } @?= "Selected: 1 of " ++ show (Map.size repos) ++ " repositories."
      selectionLine repos dirty { filterDirty = False } @?= "Selected: " ++ show (Map.size repos) ++ " of " ++ show (Map.size repos) ++ " repositories."
  , testCase "the branch filter compares with the branch, the exact tag or HEAD, also of a stale reading, and with no label" $ do
      let states = [ ("main", Current synced), ("stale-main", Stale synced), ("tag", Current (detached (Just "v1.2"))), ("stale-tag", Stale (detached (Just "v1.2")))
                   , ("none", Current (detached Nothing)), ("stale-none", Stale (detached Nothing)), ("unread", NotRead), ("failed", NeverRead) ]
          detached tag = synced { readingHead = DetachedHead tag }
          repos = Map.fromList [(name, RepoStatus state [] Nothing Nothing JobIdle) | (name, state) <- states]
          selected term = Map.keys (filterMap repos (RepoFilters False "" term ""))
      selected "HEAD" @?= ["none", "stale-none"]
      selected "head" @?= ["none", "stale-none"]
      selected "!HEAD" @?= ["failed", "main", "stale-main", "stale-tag", "tag", "unread"]
      selected "V1 !MAIN" @?= ["stale-tag", "tag"]
      selected "main" @?= ["main", "stale-main"]
      forM_ ["stale", "ok", "detached", "failed", "read", "[#1]", "..."] $ \label -> selected label @?= []
  , testCase "the columns share a row in the order of their importance" $ do
      let share room = Map.toList (shareCells room [('n', 4), ('s', 11), ('n', 16), ('b', 8), ('s', 24), ('n', 40)])
      share 100 @?= [('b', 8), ('n', 40), ('s', 24)]
      share 30 @?= [('b', 3), ('n', 16), ('s', 11)]
      share 10 @?= [('b', 0), ('n', 4), ('s', 6)]
      share (-3) @?= [('b', 0), ('n', 0), ('s', 0)]
  , testCase "the dashboard's status reply is accepted as a whole or not at all" $ do
      let oid = B.replicate 40 97
          rows = B.concat . map (<> "\n")
          headed more = rows (["# branch.oid " <> oid, "# branch.head main"] ++ more)
          compared = ["# branch.upstream origin/main", "# branch.ab +2 -3"]
          reply = Summary "main" oid (Just "origin/main") (Just (Distance 2 3))
          refused text = either (const True) (const False) (parseStatusSummary text)
          huge = C.pack (show (toInteger (maxBound :: Int) + 1))
      parseStatusSummary (headed compared) @?= Right (reply 0 0)
      parseStatusSummary (headed ("# stash 3" : "# branch.future x" : compared ++ ["? new", "! ignored"])) @?= Right (reply 1 0)
      parseStatusSummary (headed ["# branch.upstream origin/main"]) @?= Right (Summary "main" oid (Just "origin/main") Nothing 0 0)
      parseStatusSummary (rows ["# branch.oid (initial)", "# branch.head main", "# branch.upstream origin/main"])
        @?= Right (Summary "main" "(initial)" (Just "origin/main") Nothing 0 0)
      parseStatusSummary (rows ["# branch.oid (initial)", "# branch.head (detached)"]) @?= Right (Summary "(detached)" "(initial)" Nothing Nothing 0 0)
      map (either (const True) (const False) . parseStatus . C.map (\char -> if char == '\n' then '\0' else char))
        [rows ["# branch.oid (initial)", "# branch.head " <> name] | name <- ["(detached)", "HEAD", "main"]] @?= [True, True, False]
      -- Zeros stand for no object. A path that was added has them, and no commit does.
      forM_ [40, 64] $ \width -> do
        let zeros = B.replicate width 48
            some = B.replicate width 97
            replyFor commit = rows (["# branch.oid " <> commit, "# branch.head main"] ++ ["# branch.upstream origin/main", "# branch.ab +0 -0"]
              ++ ["1 A. N... 000000 100644 100644 " <> zeros <> " " <> some <> " new"])
        parseStatusSummary (replyFor some) @?= Right (Summary "main" some (Just "origin/main") (Just (Distance 0 0)) 1 0)
        parseStatusSummary (replyFor zeros) @?= Left "git status: a commit that cannot exist"
      let bad = [ "", "\n", headed ["# branch.ab +0 -0"], headed (compared ++ ["# branch.ab +2 -3"]), headed ("# branch.upstream origin/main" : compared)
                , headed ["? new", "# branch.upstream origin/main"], headed ["# branch.oid " <> oid], headed ["# branch.head main"]
                , rows ["# branch.head main"], rows ["# branch.oid " <> oid], rows ["# branch.oid " <> B.take 39 oid, "# branch.head main"]
                , rows ["# branch.oid " <> oid, "# branch.head two words"], rows ["# branch.oid " <> oid, "# branch.head a..b"]
                , headed ["# branch.upstream origin/ma:in"], rows ["# branch.oid (initial)", "# branch.head main", "# branch.upstream up", "# branch.ab +0 -0"]
                , headed compared <> "? cut", headed (compared ++ [""]), headed (compared ++ ["x new"]), headed (compared ++ ["? "]) ]
            ++ [ headed ["# branch.upstream origin/main", "# branch.ab " <> counts]
               | counts <- ["+? -?", "+0", "-0 +0", "+-1 -0", "+1 -", "+NaN -0", "+Infinity -0", "+1.0 -0", "+True -0", "+" <> huge <> " -0", "+0 -0 ", "+\xff -0", ""] ]
      [text | text <- bad, not (refused text)] @?= []
  ]
  where
    tableRow room state = drop 4 (plainText (getPrint Utf8 (TableWidths 1 1 0 room 0 0) 1 "n" (RepoStatus state [] Nothing Nothing JobIdle)))
    plainText ('\ESC' : more) = plainText (drop 1 (dropWhile (/= 'm') more))
    plainText (char : more) = char : plainText more
    plainText [] = []

-- ---------------------------------------------------------------------------
-- Measurements

measured :: Sandbox -> FilePath -> IO (Either Report Reading)
measured sandbox = measuredWith sandbox []

measuredWith :: Sandbox -> [(String, String)] -> FilePath -> IO (Either Report Reading)
measuredWith sandbox more path = do
  how <- openGitIn (sandboxRoot sandbox </> "bin" </> "git")
    (more ++ filter ((`notElem` map fst more) . fst) (productEnvironment sandbox)) >>= either (assertFailure . C.unpack) lookingWith
  measure Utf8 how path

isRead :: Sandbox -> FilePath -> Reading -> Assertion
isRead sandbox path expected = measured sandbox path >>= (@?= Right expected)

refuses :: Either Report Reading -> String -> [String] -> Assertion
refuses result label texts = case result of
  Right reading -> assertFailure ("measured " ++ show reading)
  Left report -> do
    (operation report, resultState report) @?= (label, Failed)
    forM_ texts $ \text -> assertBool (text ++ " is not in " ++ show report) (any (text `isInfixOf`) (summary report))

branch :: ByteString -> Comparison -> Reading
branch name comparison = synced { readingHead = BornBranch name comparison }

inSync :: Comparison
inSync = Compared (Distance 0 0)

statusTests :: TestTree
statusTests = testGroup "status" [readingTests, comparisonTests, headTests, unfinishedTests, faultTests, ownTests, observationTests]

comparisonTests :: TestTree
comparisonTests = testGroup "comparison"
  [ testCase "in sync, ahead, behind, diverged, and each with changes" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          expect ahead behind = do
            isRead sandbox path (branch "main" (Compared (Distance ahead behind)))
            write path "new" "untracked\n" >> write path "b" "changed\n"
            isRead sandbox path (branch "main" (Compared (Distance ahead behind))) { readingChanged = 2 }
            removeFile (path </> "new") >> void (fixtureGit sandbox path ["checkout", "-q", "--", "b"])
      expect 0 0
      advanceRemote sandbox repo "theirs\n"
      -- As last fetched: what the remote has by now is not known.
      expect 0 0
      _ <- fixtureGit sandbox path ["fetch", "-q"]
      expect 0 1
      write path "c" "ours\n" >> commitAll sandbox path "ours"
      write path "c" "ours again\n" >> commitAll sandbox path "ours again"
      expect 2 1
      _ <- fixtureGit sandbox path ["rebase", "-q", "origin/main"]
      expect 2 0
  , testCase "no upstream, never pushed, a remote alone, and an upstream that cannot be compared" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git = void . fixtureGit sandbox path
          none = isRead sandbox path (branch "topic" NoUpstreamSet)
          cannot = isRead sandbox path (branch "topic" CannotCompare)
      git ["switch", "-q", "-c", "topic"] >> none
      write path "a" "local only\n" >> commitAll sandbox path "local only" >> none
      git ["config", "branch.topic.remote", "origin"] >> none
      git ["config", "push.default", "current"] >> git ["config", "remote.pushDefault", "origin"] >> none
      git ["config", "branch.topic.merge", "refs/heads/topic"] >> cannot
      git ["push", "-q", "origin", "topic"] >> isRead sandbox path (branch "topic" inSync)
      -- Deleted there and not pruned here, Git goes on comparing with what it has. Pruned, it cannot.
      _ <- fixtureGit sandbox (repoRemote repo) ["update-ref", "-d", "refs/heads/topic"]
      isRead sandbox path (branch "topic" inSync)
      git ["fetch", "-q", "--prune"] >> cannot
      git ["config", "--unset-all", "remote.origin.fetch"] >> cannot
      git ["config", "--unset", "branch.topic.remote"] >> cannot
      git ["config", "--unset", "branch.topic.merge"] >> none
  , testCase "an upstream without a mapping for it, and names that look like patterns or options" $ withSandbox $ \sandbox ->
      forM_ ["main", "a.b+c|d", "-x", "x=y", "\xc3\xa4", "\xc3\xa4\xff", "\xff"] $ \name -> do
        repo <- newRepo sandbox "repo"
        let path = repoPath repo
            tables = B.any (== 0xff) name
        head' <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        -- Not every file system can hold a reference of this name.
        when tables $ void (fixtureGit sandbox path ["refs", "migrate", "--ref-format=reftable"])
        _ <- fixtureGitInput sandbox path ["update-ref", "--stdin", "-z"] ("update refs/heads/" <> name <> "\0" <> head' <> "\0\0"
          <> if name == "main" then "" else "symref-update HEAD\0refs/heads/" <> name <> "\0\0\0")
        let section = "[branch \"" <> name <> "\"]\n\tremote = origin\n\tmerge = refs/heads/main\n"
            -- Git compares patterns with the characters of the locale, and in UTF-8 a stray byte is none.
            everywhere expected = forM_ ["C", "en_US.UTF-8"] $ \locale ->
              measuredWith sandbox [("LC_ALL", locale)] path >>= assertEqual locale (Right (branch name expected))
        when (name /= "main") $ do
          everywhere NoUpstreamSet
          B.appendFile (path </> ".git" </> "config") section
        everywhere inSync
        _ <- fixtureGit sandbox path ["config", "--replace-all", "remote.origin.fetch", "+refs/heads/other:refs/remotes/origin/other"]
        everywhere CannotCompare
        -- The same without another branch's settings beside it, and with nothing but another branch's.
        when (name /= "main") $ do
          _ <- fixtureGit sandbox path ["config", "--remove-section", "branch.main"]
          everywhere CannotCompare
          settings <- B.readFile (path </> ".git" </> "config")
          B.writeFile (path </> ".git" </> "config") (fst (B.breakSubstring section settings))
          everywhere NoUpstreamSet
          _ <- fixtureGit sandbox path ["config", "branch.main.merge", "refs/heads/main"]
          everywhere NoUpstreamSet
        removePathForcibly path >> removePathForcibly (repoRemote repo)
  , testCase "a local upstream counts, and one that is no commit does not" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      _ <- fixtureGit sandbox path ["switch", "-q", "-c", "topic", "--track", "main"]
      isRead sandbox path (branch "topic" inSync)
      _ <- fixtureGit sandbox path ["switch", "-q", "main"]
      blob <- fixtureGit sandbox path ["rev-parse", "HEAD:a"]
      B.writeFile (path </> ".git" </> "refs" </> "remotes" </> "origin" </> "main") (blob <> "\n")
      -- Git complains on stderr here, so there is no reading at all.
      result <- measured sandbox path
      refuses result "Status" ["Git wrote to stderr"]
  ]

headTests :: TestTree
headTests = testGroup "HEAD" $
  [ testCase ("a branch, no commit yet, detached, and with a tag, as " ++ format) $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git = void . fixtureGit sandbox path
      git ["refs", "migrate", "--ref-format=" ++ format] `unlessFormat` format
      isRead sandbox path (branch "main" inSync)
      git ["switch", "-q", "--detach"]
      isRead sandbox path synced { readingHead = DetachedHead Nothing }
      git ["tag", "v1.2.0"]
      isRead sandbox path synced { readingHead = DetachedHead (Just "v1.2.0") }
      forM_ ["(detached)", "(null)", "(unknown)", "(odd"] $ \name -> do
        git ["update-ref", "refs/heads/" ++ name, "HEAD"]
        git ["symbolic-ref", "HEAD", "refs/heads/" ++ name]
        isRead sandbox path (branch (C.pack name) NoUpstreamSet)
      -- Git warns that this name is ambiguous, and what it says next to a warning is not believed.
      git ["update-ref", "refs/heads/HEAD", "HEAD"] >> git ["symbolic-ref", "HEAD", "refs/heads/HEAD"]
      measured sandbox path >>= \result -> refuses result "Status" ["Git wrote to stderr", "ambiguous"]
      git ["symbolic-ref", "HEAD", "refs/heads/(null)"] >> git ["update-ref", "-d", "refs/heads/HEAD"]
      git ["symbolic-ref", "HEAD", "refs/heads/empty"]
      -- A name in parentheses can belong to a branch without a commit as well.
      git ["update-ref", "-d", "refs/heads/(detached)"] >> git ["symbolic-ref", "HEAD", "refs/heads/(detached)"]
      fmap readingHead <$> measured sandbox path >>= (@?= Right (UnbornBranch "(detached)"))
      git ["symbolic-ref", "HEAD", "refs/heads/empty"]
      git ["rm", "-q", "--cached", "-r", "."]
      isRead sandbox path (Reading (UnbornBranch "empty") 2 0 [])
      git ["config", "branch.empty.remote", "origin"] >> git ["config", "branch.empty.merge", "refs/heads/main"]
      isRead sandbox path (Reading (UnbornBranch "empty") 2 0 [])
  | format <- ["files", "reftable"] ]
  ++
  [ testCase "HEAD outside of the branches is no branch called (null)" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      _ <- fixtureGit sandbox (repoPath repo) ["update-ref", "refs/other/x", "HEAD"]
      writeFile (repoPath repo </> ".git" </> "HEAD") "ref: refs/other/x\n"
      result <- measured sandbox (repoPath repo)
      refuses result "Status HEAD" ["not a branch"]
  ]
  where unlessFormat action format = unless (format == "files") action

unfinishedTests :: TestTree
unfinishedTests = testGroup "unfinished operations" $
  [ testCase (unwords (take 2 command) ++ " as " ++ label ++ ", unmerged, resolved and ended") $ withSandbox $ \sandbox -> do
      path <- diverged sandbox format "repo"
      let git = void . fixtureGit sandbox path
      when ("revert" `elem` command) $ do
        write path "a" "ours again\n" >> commitAll sandbox path "again" >> git ["push", "-q"]
      peer <- newRepo sandbox "peer"
      before <- measured sandbox path
      before @?= Right synced
      fixtureGitFails sandbox path command
      let state found changed unmerged = do
            result <- measured sandbox path
            fmap (\reading -> (operations reading, readingChanged reading, readingUnmerged reading)) result @?= Right (found, changed, unmerged)
            fmap (measuredOk . Current) result @?= Right False
      -- The merge brings the other branch's second commit along.
      state expected (if expected == [Merge] then 2 else 1) 1
      -- Resolved to what HEAD has: no change is left, only the operation.
      git ["checkout", "-q", "HEAD", "--", "a", "b"]
      state expected 0 0
      write path "a" "resolved\n" >> git ["add", "a"]
      state expected 1 0
      isRead sandbox (repoPath peer) synced
      git [concat (take 1 command), "--abort"]
      isRead sandbox path synced
  | (label, format) <- [("files", []), ("reftable", ["--ref-format=reftable"])]
  , (command, expected) <- [ (["merge", "other"], [Merge]), (["cherry-pick", "other~1"], [CherryPick]), (["revert", "--no-edit", "HEAD~1"], [Revert])
                           , (["rebase", "other"], [Rebase]), (["rebase", "--apply", "other"], [Rebase]) ] ]
  ++
  [ testCase "between two picks or reverts the list says what the series is" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      let git = void . fixtureGit sandbox path
          found = fmap operations <$> measured sandbox path
      fixtureGitFails sandbox path ["cherry-pick", "other~2..other"]
      found >>= (@?= Right [CherryPick])
      write path "a" "resolved\n" >> commitAll sandbox path "by hand"
      doesFileExist (path </> ".git" </> "CHERRY_PICK_HEAD") >>= (@?= False)
      found >>= (@?= Right [CherryPick])
      write path ".git/sequencer/todo" "revert 1234567 x\n" >> found >>= (@?= Right [Revert])
      write path ".git/sequencer/todo" "something else\n" >> found >>= (@?= Right [Sequence])
      removeFile (path </> ".git/sequencer/todo") >> found >>= (@?= Right [Sequence])
      git ["cherry-pick", "--quit"]
      found >>= (@?= Right [])
  , testCase "am, bisect, a merge without a conflict, and unmerged entries without an operation" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox [] "repo"
      let git = void . fixtureGit sandbox path
          state = fmap (\reading -> (operations reading, readingUnmerged reading)) <$> measured sandbox path
      patch <- fixtureGit sandbox path ["format-patch", "-1", "other~1", "--stdout"]
      write (sandboxRoot sandbox) "patch" patch
      fixtureGitFails sandbox path ["am", sandboxRoot sandbox </> "patch"]
      state >>= (@?= Right ([ApplyPatches], 0))
      git ["am", "--abort"] >> state >>= (@?= Right ([], 0))
      git ["bisect", "start"] >> state >>= (@?= Right ([Bisect], 0))
      git ["bisect", "reset"] >> state >>= (@?= Right ([], 0))
      git ["merge", "-q", "--no-commit", "-s", "ours", "other"] >> state >>= (@?= Right ([Merge], 0))
      git ["merge", "--abort"] >> state >>= (@?= Right ([], 0))
      write path "a" "stashed\n" >> git ["stash", "-q"]
      write path "a" "committed\n" >> commitAll sandbox path "between"
      fixtureGitFails sandbox path ["stash", "pop"]
      state >>= (@?= Right ([], 1))
  , testCase "a linked worktree has operations of its own, and references named like markers are none" $
      forM_ [[], ["--ref-format=reftable"]] $ \format -> withSandbox $ \sandbox -> do
        path <- diverged sandbox format "repo"
        let linked = scanRoot sandbox </> "linked"
            git = void . fixtureGit sandbox path
            found place = fmap operations <$> measured sandbox place
        git ["worktree", "add", "-q", "-b", "side", linked, "main"]
        fixtureGitFails sandbox linked ["cherry-pick", "other~1"]
        found linked >>= (@?= Right [CherryPick])
        isRead sandbox path synced
        forM_ ["refs/heads/", "refs/tags/"] $ \place -> forM_ ["MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD"] $ \name ->
          git ["update-ref", place ++ name, "HEAD"]
        isRead sandbox path synced
        _ <- fixtureGit sandbox linked ["cherry-pick", "--abort"]
        found linked >>= (@?= Right [])
        fixtureGitFails sandbox path ["merge", "other"]
        found path >>= (@?= Right [Merge])
        found linked >>= (@?= Right [])
  , testCase "a marker that cannot be looked for is not absent" $ withSandbox $ \sandbox -> do
      path <- diverged sandbox ["--ref-format=reftable"] "repo"
      forM_ ["echo CHERRY_PICK_HEAD; exit 0", "echo CHERRY_PICK_HEAD; exit 2", "echo 'error: failed' >&2; exit 1", "exit 128"] $ \answer ->
        answering sandbox "\"$1 $3\" = 'show-ref CHERRY_PICK_HEAD'" answer $ do
          result <- measured sandbox path
          refuses result "Status operations" ["CHERRY_PICK_HEAD"]
      isRead sandbox path synced
  ]
  where operations = operationsIn . readingOperations
        operationsIn found = nub [kind | InProgress kind _ <- found]

-- | Lets the stand-in for Git answer one kind of call while the action runs. That it did is checked. The program is
-- written once in a sandbox and reads each answer, because macOS takes its time with every new executable file.
answering :: Sandbox -> String -> String -> IO a -> IO a
answering sandbox condition answer action = do
  let marker = sandboxRoot sandbox </> "answered"
      program = sandboxRoot sandbox </> "bin" </> "git"
      kept = sandboxRoot sandbox </> "bin" </> "git-plain"
      answers = sandboxRoot sandbox </> "answer"
  prepared <- doesPathExist kept
  unless prepared $ do
    renameFile program kept
    writeProgram program ["#!/bin/sh", "root=${0%/bin/*}", "if [ -f \"$root/answer\" ]; then . \"$root/answer\"; fi", "exec \"$root/bin/git-plain\" \"$@\""]
  writeFile answers ("if [ " ++ condition ++ " ]; then : > \"$root/answered\"; " ++ answer ++ "; fi\n")
  result <- action
  removeFile answers
  doesFileExist marker >>= assertBool ("no call matched " ++ condition)
  removeFile marker
  return result

faultTests :: TestTree
faultTests = testGroup "replies that cannot be trusted"
  [ testCase "each query that fails or answers badly fails the look and is named" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git = void . fixtureGit sandbox path
          real = "\"$root/bin/git-plain\" \"$@\""
          check label condition cases = forM_ cases $ \(answer, texts) ->
            answering sandbox condition answer (measured sandbox path) >>= \result -> refuses result label texts
      check "Status location" "\"$1 $2\" = 'rev-parse --show-ref-format'"
        [ ("exit 128", ["status 128"]), ("exit 0", ["as expected"]), ("printf 'files\\ntrue\\n\\n'; exit 0", ["did not name"])
        , ("printf 'files\\ntrue\\n\\n/x'; exit 0", ["did not name"]), ("printf 'files\\nmaybe\\n\\n/x\\n'; exit 0", ["as expected"])
        , ("printf 'other\\ntrue\\n\\n/x\\n'; exit 0", ["as expected"]), ("printf 'files\\ntrue\\n\\n/nowhere\\n'; exit 0", ["nowhere"]) ]
      let status = check "Status" "\"$1\" = status"
      status [ ("exit 0", ["incomplete records"]), ("exit 7", ["status 7"]), (real ++ " | grep -v branch.oid; exit 0", ["invalid branch status"])
             , (real ++ " | grep -v branch.upstream; exit 0", ["without an upstream"]), (real ++ "; " ++ real ++ "; exit 0", ["invalid branch status"])
             , (real ++ "; printf '? cut'; exit 0", ["incomplete records"]), (real ++ "; echo noise; exit 0", ["unexpected record"])
             , (real ++ " | sed 's/^# branch.oid .*/# branch.oid 0000000000000000000000000000000000000000/'; exit 0", ["cannot exist"])
             , (real ++ "; kill -9 $$", ["signal 9"]) ]
      -- The same words with a good answer: what stderr says is not weighed.
      status [ (real ++ "; echo \"warning: could not open directory 'closed/'\" >&2; exit 0", ["Git wrote to stderr", "could not open directory"])
             , (real ++ "; echo 'warning: something harmless' >&2; exit 0", ["Git wrote to stderr", "something harmless"])
             , ("echo '# branch.head main'; echo 'error: index' >&2; exit 0", ["invalid branch status", "Git wrote to stderr", "error: index"]) ]
      git ["switch", "-q", "-c", "topic"]
      check "Status upstream" "\"$1\" = config" [("exit 3", ["status 3"]), ("echo refs/heads/x; exit 1", ["returned output"]), ("printf refs/heads/x; exit 0", ["incomplete records"])
        , ("exit 0", ["invalid branch settings"]), ("printf 'user.name\\nx\\0'; exit 0", ["invalid branch settings"])]
      git ["switch", "-q", "--detach"]
      check "Status HEAD" "\"$1\" = symbolic-ref"
        [("exit 128", ["did not say"]), ("echo refs/heads/main; exit 0", ["not what Git's status says"]), ("echo nonsense; exit 0", ["did not say"]), ("echo x >&2; exit 1", ["did not say"])]
      check "Status exact tag" "\"$1\" = tag" [ ("exit 9", ["status 9"]), ("echo 'error: x' >&2; exit 0", ["empty exact-tag list"])
        , ("printf v1; exit 0", ["invalid exact-tag list"]), ("printf 'v1\\n\\n'; exit 0", ["invalid exact-tag list"]), ("echo 'v1 x'; exit 0", ["invalid exact-tag list"]) ]
      git ["tag", "v1"]
      check "Status exact tag" "\"$1\" = describe" [("exit 128", ["status 128"]), ("echo 'a b'; exit 0", ["exact tag"]), ("exit 0", ["exact tag"])]
      isRead sandbox path synced { readingHead = DetachedHead (Just "v1") }
  , testCase "a directory that Git cannot read hides nothing" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      isRead sandbox path synced
      write path "closed/new" "hidden\n"
      setFileMode (path </> "closed") 0
      porcelain <- fixtureGit sandbox path ["status", "--porcelain=v2"]
      result <- measured sandbox path
      setFileMode (path </> "closed") 0o755
      porcelain @?= ""
      refuses result "Status" ["Git wrote to stderr", "closed/"]
      isRead sandbox path synced { readingChanged = 1 }
  ]

ownTests :: TestTree
ownTests = testGroup "the selected directory's own repository"
  [ testCase "a hollow directory in another repository, also when that one names it as its working tree" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "outer"
      let hollow = repoPath repo </> "inner"
      createDirectoryIfMissing True (hollow </> ".git")
      measured sandbox hollow >>= \result -> refuses result "Status location" ["Not a repository of its own"]
      own sandbox [] hollow OwnRepository >>= (@?= Just "Not a repository of its own: Git finds another one from here")
      _ <- fixtureGit sandbox (repoPath repo) ["config", "core.worktree", hollow]
      measured sandbox hollow >>= \result -> refuses result "Status location" ["Not a repository of its own"]
  , testCase "a working tree elsewhere, a bare .git, and a broken .git file" $ withSandbox $ \sandbox -> do
      [repo, other] <- mapM (newRepo sandbox) ["repo", "other"]
      let path = repoPath repo
      _ <- fixtureGit sandbox path ["config", "core.worktree", repoPath other]
      measured sandbox path >>= \result -> refuses result "Status location" ["does not use this directory"]
      own sandbox [] path OwnRepository >>= (@?= Nothing)
      _ <- fixtureGit sandbox path ["config", "--unset", "core.worktree"]
      _ <- fixtureGit sandbox path ["config", "core.bare", "true"]
      measured sandbox path >>= \result -> refuses result "Status location" ["does not use this directory"]
      own sandbox [] path OwnRepository >>= (@?= Nothing)
      let broken = repoPath other </> "broken"
      createDirectory broken
      writeFile (broken </> ".git") "gitdir: /nowhere\n"
      measured sandbox broken >>= \result -> refuses result "Status location" ["status 128"]
      own sandbox [] broken OwnRepository >>= assertBool "a broken .git file" . (/= Nothing)
  , testCase "linked, symbolic, separate and strangely named places are their own" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          linked = scanRoot sandbox </> "line\nbreak"
      _ <- fixtureGit sandbox path ["worktree", "add", "-q", "-b", "side", linked]
      isRead sandbox linked (branch "side" NoUpstreamSet)
      -- What Git says about a .git file is compared with the file.
      forM_ ["/nowhere", path </> ".git"] $ \place ->
        answering sandbox "\"$1 $2\" = 'rev-parse --show-ref-format'" ("printf 'files\\ntrue\\n\\n" ++ place ++ "\\n'; exit 0") $
          measured sandbox linked >>= \result -> refuses result "Status location" []
      gitfile <- B.readFile (linked </> ".git")
      writeFile (linked </> ".git") "gitdir: ../repo/.git/worktrees/line-break\n"
      isRead sandbox linked (branch "side" NoUpstreamSet)
      B.writeFile (linked </> ".git") gitfile
      createSymbolicLink path (scanRoot sandbox </> "link")
      isRead sandbox (scanRoot sandbox </> "link") synced
      odd' <- newRepo sandbox "odd\nname \xe4"
      isRead sandbox (repoPath odd') synced
      _ <- fixtureGit sandbox path ["init", "-q", "--separate-git-dir", sandboxRoot sandbox </> "separate"]
      doesFileExist (path </> ".git") >>= (@?= True)
      isRead sandbox path synced
  , testCase "variables that select a repository are not followed" $ withSandbox $ \sandbox -> do
      [repo, other] <- mapM (newRepo sandbox) ["repo", "other"]
      write (repoPath other) "a" "changed\n"
      let selecting = [("GIT_DIR", repoPath other </> ".git"), ("GIT_WORK_TREE", repoPath other), ("GIT_INDEX_FILE", repoPath other </> ".git" </> "index")]
      measuredWith sandbox selecting (repoPath repo) >>= (@?= Right synced)
  , testCase "another index or list of shallow commits is not followed, although Git's list of variables lacks it" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git = void . fixtureGit sandbox path
          clean = sandboxRoot sandbox </> "clean-index"
          shallow = sandboxRoot sandbox </> "shallow"
      copyFile (path </> ".git" </> "index") clean
      write path "a" "staged\n" >> git ["add", "a"] >> write path "a" "staged and changed\n"
      measuredWith sandbox [("GIT_INDEX_FILE", clean)] path >>= (@?= Right synced { readingChanged = 1 })
      git ["switch", "-q", "-c", "topic", "--track", "main"] >> git ["commit", "-q", "-a", "-m", "ours"]
      fixtureGit sandbox path ["rev-parse", "HEAD"] >>= B.writeFile shallow . (<> "\n")
      -- Git would count from the shallow commit.
      told <- fixtureGit sandbox path ["--shallow-file", shallow, "status", "--porcelain=v2", "--branch"]
      assertBool (show told) ("# branch.ab +1 -1" `B.isInfixOf` told)
      answering sandbox "\"$2\" = --local-env-vars" "\"$root/bin/git-plain\" \"$@\" | grep -v SHALLOW; exit 0" $
        measuredWith sandbox [("GIT_SHALLOW_FILE", shallow)] path >>= (@?= Right (branch "topic" (Compared (Distance 1 0))))
  , testCase "a list of variables that is cut, foreign or doubled is refused, and configuration still arrives" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let program = sandboxRoot sandbox </> "bin" </> "git"
          real = "\"$root/bin/git-plain\" \"$@\""
          refused answer = answering sandbox "\"$2\" = --local-env-vars" answer (openGitIn program (productEnvironment sandbox))
            >>= either (assertBool answer . B.isInfixOf "list of its variables") (const (assertFailure ("accepted: " ++ answer)))
      mapM_ refused
        [ "exit 0", "printf '\\n'; exit 0", real ++ " | head -5; exit 0", "printf %s \"$(" ++ real ++ ")\"; exit 0", real ++ "; echo PATH; exit 0", real ++ "; echo 'GIT_X Y'; exit 0"
        , real ++ "; echo GIT_; exit 0", real ++ "; echo GIT_DIR; exit 0", real ++ " | grep -v GIT_INDEX_FILE; exit 0", real ++ " | grep -v GIT_COMMON_DIR; exit 0" ]
      write (repoPath repo) "new" "new\n" >> writeFile (sandboxRoot sandbox </> "excluded") "new\n"
      let configured = [("GIT_CONFIG_COUNT", "1"), ("GIT_CONFIG_KEY_0", "core.excludesFile"), ("GIT_CONFIG_VALUE_0", sandboxRoot sandbox </> "excluded")]
      measured sandbox (repoPath repo) >>= (@?= Right synced { readingChanged = 1 })
      measuredWith sandbox configured (repoPath repo) >>= (@?= Right synced)
      answering sandbox "\"$2\" = --local-env-vars" (real ++ "; echo GIT_FUTURE_2; exit 0") $
        measured sandbox (repoPath repo) >>= (@?= Right synced { readingChanged = 1 })
  , testCase "an owner that Git does not trust is refused by Git's own check" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          stranger = [("GIT_TEST_ASSUME_DIFFERENT_OWNER", "1")]
      measuredWith sandbox stranger path >>= \result -> refuses result "Status location" ["dubious ownership"]
      own sandbox stranger path OwnRepository >>= assertBool "Fetch, too" . maybe False ("dubious ownership" `isInfixOf`)
      own sandbox stranger path OwnWorktree >>= assertBool "Pull and Switch, too" . maybe False ("dubious ownership" `isInfixOf`)
      _ <- fixtureGit sandbox (sandboxRoot sandbox) ["config", "--file", sandboxRoot sandbox </> "gitconfig", "safe.directory", path]
      measuredWith sandbox stranger path >>= (@?= Right synced)
  ]
  where
    own sandbox more path scope = do
      how <- openGitIn (sandboxRoot sandbox </> "bin" </> "git") (more ++ productEnvironment sandbox) >>= either (assertFailure . C.unpack) lookingWith
      either (Just . C.unpack) (const Nothing) <$> ownRepository how path scope

observationTests :: TestTree
observationTests = testGroup "looking changes nothing"
  [ testCase "an index with old file times is not rewritten, where Git alone would" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          index = B.readFile (path </> ".git" </> "index")
      mapM_ (touch . (path </>)) ["a", "b"]
      before <- index
      isRead sandbox path synced
      _ <- fixtureGit sandbox path ["switch", "-q", "--detach"]
      mapM_ (touch . (path </>)) ["a", "b"]
      detached <- index
      isRead sandbox path synced { readingHead = DetachedHead Nothing }
      index >>= assertEqual "the index after a look" detached
      _ <- fixtureGit sandbox path ["status"]
      after <- index
      assertBool "Git alone rewrites it" (after /= detached && before /= after)
  , testCase "untracked files count as Git normally counts them, whatever is configured" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
      forM_ ["one", "two", "three"] $ \name -> write path ("dir/" ++ name) "new\n"
      write path "single" "new\n" >> write path ".gitignore" "skipped\n" >> write path "skipped" "ignored\n"
      forM_ [("no", 0 :: Int), ("normal", 3), ("all", 5)] $ \(mode, plainly) -> do
        _ <- fixtureGit sandbox path ["config", "status.showUntrackedFiles", mode]
        length . C.lines <$> fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= plainly)
        isRead sandbox path synced { readingChanged = 3 }
  , testCase "a submodule's changes count once each, also where its settings hide them, and its index stays" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          sub = path </> "sub"
          git place = void . fixtureGit sandbox place
          everywhere expected = do
            git path ["config", "--unset-all", "submodule.sub.ignore"] `whenSet` path
            isRead sandbox path expected
            git path ["config", "submodule.sub.ignore", "all"]
            isRead sandbox path expected
          whenSet action place = do
            listed <- fixtureGit sandbox place ["config", "--local", "--list"]
            when ("submodule.sub.ignore" `B.isInfixOf` listed) action
      withSubmodule sandbox path
      git path ["push", "-q"]
      withSubmodule' sandbox sub
      git path ["add", "sub"] >> git path ["commit", "-q", "-m", "nested"] >> git path ["push", "-q"]
      everywhere synced
      -- The submodule itself is a repository of its own, too.
      measured sandbox sub >>= either (assertFailure . show) (const (return ()))
      let childIndex = B.readFile (path </> ".git" </> "modules" </> "sub" </> "index")
      touch (sub </> "a")
      before <- childIndex
      everywhere synced
      childIndex >>= assertEqual "the submodule's index after a look" before
      git sub ["status"]
      childIndex >>= assertBool "Git alone rewrites it" . (/= before)
      let dirty = synced { readingChanged = 1 }
          clean = git sub ["checkout", "-q", "--", "."] >> git sub ["clean", "-q", "-f"]
      write sub "a" "inside\n" >> everywhere dirty >> clean
      write sub "new" "inside\n" >> everywhere dirty >> clean
      write (sub </> "deep") "a" "deeper\n" >> everywhere dirty >> git (sub </> "deep") ["checkout", "-q", "--", "."]
      everywhere synced
      moveSubmodule sandbox path >> everywhere dirty
      git path ["add", "sub"] >> everywhere dirty
  , testCase "no transport starts, not even for an object that a partial clone lacks" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      forM_ ["uploadpack.allowFilter", "uploadpack.allowAnySHA1InWant"] $ \name -> fixtureGit sandbox (repoRemote repo) ["config", name, "true"]
      let partial = scanRoot sandbox </> "partial"
      _ <- fixtureGit sandbox (scanRoot sandbox) ["clone", "-q", "--no-checkout", "--filter=blob:none", "file://" ++ repoRemote repo, partial]
      _ <- fixtureGit sandbox partial ["read-tree", "HEAD"]
      let missing = length . filter ("?" `B.isPrefixOf`) . C.lines <$> fixtureGit sandbox partial ["rev-list", "--objects", "--all", "--missing=print"]
      missing >>= (@?= 1)
      isRead sandbox partial synced { readingChanged = 2 }
      how <- openGitIn (sandboxRoot sandbox </> "bin" </> "git") (productEnvironment sandbox) >>= either (assertFailure . C.unpack) return
      blob <- fixtureGit sandbox partial ["rev-parse", "HEAD:a"]
      looking <- forObservation how
      guarded <- asking looking partial ["cat-file", "-p", blob]
      assertBool (show guarded) (either (const True) (const False) guarded)
      missing >>= (@?= 1)
      -- The same call without the restrictions does fetch it.
      asking how partial ["cat-file", "-p", blob] >>= (@?= Right "one\n")
      missing >>= (@?= 0)
  , testCase "every state is read with a fixed number of calls" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          git = void . fixtureGit sandbox path
          calls = do
            forgetCalls sandbox
            result <- measured sandbox path
            either (assertFailure . show) (const (return ())) result
            made <- recordedCalls sandbox
            return (length [() | Call directory _ <- made, directory == path])
      forM_ [1 .. 30 :: Int] $ \number -> write path (show number) "new\n"
      calls >>= (@?= 2)
      git ["switch", "-q", "-c", "topic"] >> calls >>= (@?= 3)
      git ["switch", "-q", "--detach"] >> calls >>= (@?= 4)
      git ["tag", "v1"] >> calls >>= (@?= 5)
      git ["refs", "migrate", "--ref-format=reftable"] >> calls >>= (@?= 7)
  ]
  where
    withSubmodule' sandbox place = do
      library <- newRepo sandbox "deep-library"
      removePathForcibly (repoPath library)
      _ <- fixtureGit sandbox place ["submodule", "--quiet", "add", repoRemote library, "deep"]
      commitAll sandbox place "submodule"
