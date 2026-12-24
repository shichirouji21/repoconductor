{-# LANGUAGE OverloadedStrings #-}

module TerminalTests (terminalTests, freshKeyHost) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM, forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import System.Directory hiding (createFileLink, executable)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))
import System.IO (hFlush, stdout)
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Signals (sigKILL, signalProcess)
import Fixtures
import OS (getFreshKey, getSingleChar)
import Publish.Model
import Sandbox
import SandboxTests (alterations, leftNamed)
import Terminal
import Test.Tasty hiding (after)
import Test.Tasty.HUnit
import Test.Tasty.Providers (IsTest(..), singleTest, testPassed)

terminalTests :: TestTree
terminalTests = testGroup "terminal"
  [ singleTest "the executable under test" Identity
  , testGroup "driver"
      [ testCase "reads while it waits, so that a program can write more than the terminal holds" $ withSandbox $ \sandbox ->
          onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh"
            ["-c", "i=0; while [ $i -lt 20000 ]; do echo line$i; i=$((i+1)); done; echo finished"] $ \terminal -> do
              waitFor terminal "finished"
              text <- plain <$> transcript terminal
              length (filter ("line" `B.isPrefixOf`) (C.lines text)) @?= 20000
      , localOption (mkTimeout 20000000) $
        testCase "ends a program whose output nobody has read, as when a test fails" $ withSandbox $ \sandbox ->
          onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh"
            ["-c", "i=0; while :; do i=$((i+1)); echo $i > progress; echo unread; done"] $ \_ ->
              -- Nobody reads: the terminal fills up and the program blocks in the middle of a line.
              eventually "a program that waits for its reader" $ do
                let progress = do
                      there <- doesFileExist (sandboxRoot sandbox </> "progress")
                      if there then B.readFile (sandboxRoot sandbox </> "progress") else return ""
                before <- progress
                threadDelay 200000
                now <- progress
                return (if before == now && not (B.null now) then Just () else Nothing)
      ]
  , testGroup "fresh key"
      [ testCase "keys typed while the program works do not answer" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          send terminal "yun\r"
          release sandbox
          staysOpen terminal 1
      , testCase "keys the program has already read into its buffer do not answer" $ withHost $ \sandbox terminal -> do
          waitFor terminal "two keys>"
          send terminal "acmessage\ryyuy"
          waitFor terminal "line \"message\""
          release sandbox
          staysOpen terminal 1
      , testCase "keys sent together with an answer do not answer the next question" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          release sandbox
          waitFor terminal "question 1>"
          waitKeyRead terminal
          send terminal "uyyu"
          staysOpen terminal 2
      , testCase "a key typed before the question is on the screen does not answer it" $ withHost $ \sandbox terminal -> do
          -- The question is written, but this end does not read it: a terminal that is slow to show it.
          toTheHold terminal
          release sandbox
          _ <- eventually "the question being written" $ do
            there <- doesFileExist (sandboxRoot sandbox </> "written")
            return (if there then Just () else Nothing)
          send terminal "y"
          staysOpen terminal 1
      , testCase "a key sent at the sign of readiness counts, every time" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          release sandbox
          forM_ [1 .. 60 :: Int] $ \n -> do
            waitFor terminal ("question " <> C.pack (show n) <> ">")
            waitKeySign terminal
            send terminal "u"
            waitFor terminal ("answer " <> C.pack (show n) <> " Just 'u'")
      , testCase "the end of input is no key" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          release sandbox
          waitFor terminal "question 1>"
          waitKeyRead terminal
          send terminal "\EOT"
          waitFor terminal "answer 1 Just '\\EOT'"
      ]
  , isolationTests, cancelTests, scenarioTests, typeAheadTests, targetTests, previewTests, runTests, routeTests, unchangedTests
  ]

-- | The product under test: the executable built next to this suite, or the one the environment names.
productExecutable :: IO FilePath
productExecutable = do
  named <- lookupEnv "REPOCONDUCTOR_EXE"
  path <- case named of
    Just path -> do
      unless (isAbsolute path) $ assertFailure "REPOCONDUCTOR_EXE must be an absolute path"
      return path
    Nothing -> do
      self <- canonicalizePath =<< getExecutablePath
      -- .../t/suite/build/suite/suite and .../x/repoconductor/build/repoconductor/repoconductor
      let build = iterate takeDirectory self !! 5
      return (build </> "x" </> "repoconductor" </> "build" </> "repoconductor" </> "repoconductor")
  exists <- doesFileExist path
  unless exists $ assertFailure ("no executable at " ++ path ++ "; name one in REPOCONDUCTOR_EXE")
  return path

data Identity = Identity

-- | Not a check but a statement for the log: which executable the terminal tests drive.
instance IsTest Identity where
  testOptions = return []
  run _ _ _ = withSandbox $ \sandbox -> do
    path <- productExecutable
    let quiet = (proc path ["--version"]) { env = Just (productEnvironment sandbox), cwd = Just (sandboxRoot sandbox) }
    (_, version, _) <- readCreateProcessWithExitCode quiet ""
    (_, hash, _) <- readCreateProcessWithExitCode
      (proc (realGit sandbox) ["hash-object", "--no-filters", path])
        { env = Just (productEnvironment sandbox), cwd = Just (sandboxRoot sandbox) } ""
    return (testPassed (path ++ "\n" ++ concat (lines version) ++ ", content " ++ concat (lines hash)))

-- | Starts the product on the sandbox's repositories, after checking that they are all inside.
withProduct :: Sandbox -> [String] -> (Terminal -> IO a) -> IO a
withProduct sandbox = withProductOn sandbox [] (scanRoot sandbox)

-- | The same below a shell that owns the terminal and stays when the product ends, as it is for a user. The product's
-- process id is in the file @pid@.
underShell :: Sandbox -> (Terminal -> IO a) -> IO a
underShell sandbox action = do
  executable <- productExecutable
  requireSafeRepositories sandbox (productEnvironment sandbox) (scanRoot sandbox)
  onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh"
    [ "-c", "trap : INT; sh -c 'echo $$ > pid; exec \"$@\"' sh \"$@\"; echo '[back in the shell]'; read answer", "sh"
    , executable, "--path", scanRoot sandbox ] action

-- | The same with further environment variables, which take precedence, and another scan root.
withProductOn :: Sandbox -> [(String, String)] -> FilePath -> [String] -> (Terminal -> IO a) -> IO a
withProductOn sandbox more root arguments action = do
  executable <- productExecutable
  let environment = more ++ [variable | variable@(name, _) <- productEnvironment sandbox, name `notElem` map fst more]
  requireSafeRepositories sandbox environment root
  onTerminal environment (sandboxRoot sandbox) executable (["--path", root] ++ arguments) action

-- ---------------------------------------------------------------------------
-- A small program around the product's fresh-key read

-- | Reads two keys and a line as the dashboard does, works until the file @go@ exists, then asks question after
-- question until one is answered with something other than @u@.
freshKeyHost :: FilePath -> IO ()
freshKeyHost directory = do
  putStrLn "two keys>"
  keys <- (\a b -> [a, b]) <$> getSingleChar <*> getSingleChar
  putStrLn ("keys " ++ show keys)
  putStrLn "a line>"
  text <- getLine
  putStrLn ("line " ++ show text)
  work
  questions (1 :: Int)
  where
    work = do
      go <- doesFileExist (directory </> "go")
      unless go (threadDelay 2000 >> work)
    questions n = do
      putStr ("question " ++ show n ++ "> ")
      hFlush stdout
      writeFile (directory </> "written") ""
      key <- getFreshKey
      putStrLn ("answer " ++ show n ++ " " ++ show key)
      when (key == Just 'u') (questions (n + 1))

withHost :: (Sandbox -> Terminal -> IO a) -> IO a
withHost action = withSandbox $ \sandbox -> do
  self <- getExecutablePath
  onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) self ["--fresh-key-host", sandboxRoot sandbox] (action sandbox)

toTheHold :: Terminal -> IO ()
toTheHold terminal = do
  waitFor terminal "two keys>"
  waitKeyRead terminal
  send terminal "a"
  -- The second read follows without a prompt of its own; nothing is discarded here, so the key may come early.
  send terminal "c"
  waitFor terminal "a line>"
  waitLineRead terminal
  send terminal "message\r"
  waitFor terminal "line \"message\""

release :: Sandbox -> IO ()
release sandbox = writeFile (sandboxRoot sandbox </> "go") ""

-- | The question appears and nothing answers it; then a fresh key does.
staysOpen :: Terminal -> Int -> IO ()
staysOpen terminal n = do
  waitFor terminal ("question " <> number <> ">")
  quietFor terminal 300
  text <- plain <$> transcript terminal
  assertBool ("earlier keys answered the question:\n" ++ C.unpack text) (not (("answer " <> number) `B.isInfixOf` text))
  waitKeyRead terminal
  send terminal "y"
  waitFor terminal ("answer " <> number <> " Just 'y'")
  where number = C.pack (show n)

-- ---------------------------------------------------------------------------
-- Driving the dashboard

-- | Waits for the main menu to read a key.
menu :: Terminal -> IO ()
menu terminal = waitFor terminal "(Q)uit" >> waitKeyRead terminal

-- | Goes through the menus to a prompt for a line: the keys with the text each brings up.
promptBy :: Terminal -> [(ByteString, ByteString)] -> IO ()
promptBy terminal steps = do
  let (keys, final) = (init steps, last steps)
  forM_ keys $ \(key, text) -> send terminal key >> waitFor terminal text >> waitKeyRead terminal
  send terminal (fst final) >> waitFor terminal (snd final) >> waitLineRead terminal

-- | From the main menu to the question of Commit & Push.
ask :: Terminal -> ByteString -> IO [ByteString]
ask terminal message = do
  promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
  send terminal (message <> "\r")
  question terminal

-- | Waits for the question and returns the screen's lines: the preview and the question.
question :: Terminal -> IO [ByteString]
question terminal = waitFor terminal "any other key" >> waitKeyRead terminal >> C.lines <$> screen terminal

-- | Answers yes at once and returns the report's lines when the dashboard waits for a key again.
confirmed :: Terminal -> IO [ByteString]
confirmed terminal = send terminal "y" >> reported terminal

reported :: Terminal -> IO [ByteString]
reported terminal = do
  waitForAll terminal ["Commit & Push:", "(Q)uit"]
  waitKeyRead terminal
  reportOn terminal

reportOn :: Terminal -> IO [ByteString]
reportOn terminal =
  takeWhile (not . ("(F)ilter" `B.isPrefixOf`)) . dropWhile (/= "Commit & Push:") . C.lines <$> screen terminal

-- | The lines about one repository in a preview or report.
about :: ByteString -> [ByteString] -> [ByteString]
about name text = map (B.drop 6) (takeWhile ("      " `B.isPrefixOf`) (drop 1 (dropWhile (/= "  " <> name) text)))

heads :: Sandbox -> [Repo] -> IO [(ByteString, Maybe ByteString)]
heads sandbox repositories = forM repositories $ \repo ->
  (,) <$> fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD"] <*> (Map.lookup "refs/heads/main" <$> remoteReferences sandbox (repoRemote repo))

assertPublished :: Sandbox -> Repo -> [(Path, ChangeKind)] -> Assertion
assertPublished sandbox repo changes = do
  committed sandbox (repoPath repo) >>= (@?= changes)
  state <- heads sandbox [repo]
  forM_ state $ \(local, remote) -> remote @?= Just local

-- | Nothing at all changes in the repositories while the action runs, the Git directories included, and no recorded
-- call can write.
untouched :: Sandbox -> [FilePath] -> IO a -> IO a
untouched sandbox paths action = do
  before <- mapM (snapshotWithGitDirectory sandbox) paths
  forgetCalls sandbox
  result <- action
  after <- mapM (snapshotWithGitDirectory sandbox) paths
  forM_ (zip3 paths before after) $ \(path, old, new) -> assertUnchanged path old new
  (writingCalls <$> recordedCalls sandbox) >>= (@?= [])
  return result

-- | The main menu is back: it opens a submenu and closes it.
takesKeys :: Terminal -> IO ()
takesKeys terminal = do
  send terminal "f" >> waitFor terminal "(N)ame" >> waitKeyRead terminal
  send terminal "x" >> menu terminal

-- ---------------------------------------------------------------------------

isolationTests :: TestTree
isolationTests = testGroup "isolation through the product"
  [ testCase "its Git calls reach the record, its tag store and its commits the sandbox" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "single"
      write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        _ <- confirmed terminal
        send terminal "q"
        waitExit terminal >>= (@?= ExitSuccess)
      calls <- map callArguments <$> recordedCalls sandbox
      assertBool ("no status call in " ++ show calls) (any ("status" `elem`) calls)
      assertBool ("no commit in " ++ show calls) (["commit", "-a", "-m", "message"] `elem` calls)
      stored <- doesFileExist (home sandbox </> ".config" </> "repoconductor" </> "tags.shi")
      assertBool "no tag store in the sandbox's home" stored
      fixtureGit sandbox (repoPath repo) ["log", "-1", "--format=%an <%ae>"] >>= (@?= "Sandbox <sandbox@example.invalid>")
  ]

cancelTests :: TestTree
cancelTests = testGroup "cancelling changes nothing"
  [ testCase "a2-empty-message: no message, white space, and every answer but y" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        untouched sandbox [repoPath repo] $ do
          forM_ ["", "   "] $ \message -> do
            promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
            send terminal (message <> "\r")
            waitFor terminal "no message. Nothing was changed."
            menu terminal
            takesKeys terminal
          forM_ ["\r", "n", "\EOT", "Y", " ", "\ESC"] $ \key -> do
            text <- ask terminal "message"
            assertBool (show text) ("Will be changed (1):" `elem` text)
            send terminal key
            waitFor terminal "Commit & Push cancelled. Nothing was changed."
            menu terminal
            takesKeys terminal
        -- The same repository publishes once y is the answer.
        _ <- ask terminal "message"
        _ <- confirmed terminal
        assertPublished sandbox repo [("a", Modified), ("b", Modified)]
  , testCase "a key of several bytes is one key, at the question and at the report" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        -- An accented letter, an arrow, Alt with a: no part of it may reach the main menu as a key of its own.
        forM_ ["\195\169", "\ESC[A", "\ESCa"] $ \key -> do
          _ <- ask terminal "message"
          send terminal key
          waitFor terminal "Commit & Push cancelled. Nothing was changed."
          menu terminal
          quietFor terminal 100
          text <- screen terminal
          assertBool (show (key, text)) (not ("(M)anual" `B.isInfixOf` text) && "Nothing was changed." `B.isInfixOf` text)
          takesKeys terminal
        _ <- ask terminal "message"
        _ <- confirmed terminal
        send terminal "\195\169" >> menu terminal
        takesKeys terminal
        assertPublished sandbox repo [("a", Modified)]
  , testCase "a2-empty-message: the end of input at the message" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        untouched sandbox [repoPath repo] $ do
          promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
          send terminal "\EOT"
          () <$ waitExit terminal
  , testCase "a2-empty-message: a terminal that is closed at the message" $ closedAt $ \terminal ->
      promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
  , testCase "a2-empty-message: a terminal that is closed at the question" $ closedAt $ \terminal ->
      () <$ ask terminal "message"
  , testCase "nothing is written at the first question, at the second, after switching back and after cancelling" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      let path = repoPath repo
      write path "touched" "same\n"
      _ <- fixtureGit sandbox path ["add", "touched"]
      _ <- fixtureGit sandbox path ["commit", "-q", "-m", "touched", "touched"]
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        writeHook (path </> ".git") "post-index-change" []
        touch (path </> "touched")
        let changed text = [line | line <- about "repo" text, "  " `B.isPrefixOf` line]
        first <- untouched sandbox [path] (ask terminal "message")
        changed first @?= ["  modified      a", "  modified      b"]
        second <- untouched sandbox [path] (send terminal "u" >> question terminal)
        changed second @?= ["  modified      a", "  modified      b", "  added         new  (untracked)"]
        third <- untouched sandbox [path] (send terminal "u" >> question terminal)
        changed third @?= changed first
        untouched sandbox [path] $ do
          send terminal "n"
          waitFor terminal "Nothing was changed."
          menu terminal
      ran <- doesFileExist (path </> ".git" </> "hook-ran")
      ran @?= False
  ]
  where
    closedAt reach = withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        untouched sandbox [repoPath repo] $ do
          () <- reach terminal
          closeTerminal terminal
          () <$ waitExit terminal

-- | The scenarios of the investigation, under their names.
scenarioTests :: TestTree
scenarioTests = testGroup "scenarios"
  [ testCase "a2-scope: tracked files only" $ withSandbox $ \sandbox -> do
      (one, two, clean) <- scope sandbox
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        text <- untouched sandbox (map repoPath [one, two, clean]) (ask terminal "Fix both")
        text @?=
          [ "Commit message: Fix both"
          , "Includes: all staged and unstaged changes to tracked files. Untracked files are NOT included."
          , ""
          , "Nothing to do (1):"
          , "  clean"
          , "      in sync with its upstream as last fetched"
          , ""
          , "Will be changed (2):"
          , "  one"
          , "      main -> origin/main"
          , "      new commit, 2 paths:"
          , "        modified      a"
          , "        modified      b"
          , "      1 untracked file, not included"
          , "  two"
          , "      main -> origin/main"
          , "      new commit, 3 paths:"
          , "        modified      a"
          , "        modified      b"
          , "        deleted       c"
          , "      1 untracked file, not included"
          , ""
          , "Publish 2 repositories, tracked files only? y = yes, u = include untracked files, any other key = cancel: " ]
        before <- snapshot sandbox (repoPath clean)
        report <- confirmed terminal
        about "clean" report @?= ["nothing to do"]
        forM_ ["one", "two"] $ \name -> case about name report of
          [line] -> assertBool (show line) ("committed " `B.isPrefixOf` line && " and pushed to origin/main" `B.isSuffixOf` line)
          other  -> assertFailure (show other)
        assertPublished sandbox one [("a", Modified), ("b", Modified)]
        assertPublished sandbox two [("a", Modified), ("b", Modified), ("c", Deleted)]
        forM_ [one, two] $ \repo -> do
          fixtureGit sandbox (repoPath repo) ["status", "--porcelain", "--ignored"] >>= (@?= "?? new\n!! ignored")
          fixtureGit sandbox (repoPath repo) ["log", "-1", "--format=%B"] >>= (@?= "Fix both\n")
        snapshot sandbox (repoPath clean) >>= assertUnchanged "clean" before
  , testCase "a2-scope: untracked files on request, for this one time" $ withSandbox $ \sandbox -> do
      (one, two, _) <- scope sandbox
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        send terminal "u"
        text <- question terminal
        assertBool (show text) (any ("Untracked files are INCLUDED" `B.isInfixOf`) text)
        last text @?= "Publish 2 repositories, untracked files included? y = yes, u = leave untracked files out, any other key = cancel: "
        about "one" text @?= ["main -> origin/main", "new commit, 3 paths:", "  modified      a", "  modified      b", "  added         new  (untracked)"]
        _ <- confirmed terminal
        assertPublished sandbox one [("a", Modified), ("b", Modified), ("new", Added)]
        assertPublished sandbox two [("a", Modified), ("b", Modified), ("c", Deleted), ("new", Added)]
        fixtureGit sandbox (repoPath one) ["status", "--porcelain", "--ignored"] >>= (@?= "!! ignored")
        write (repoPath one) "a" "again\n"
        write (repoPath one) "newer" "x"
        next <- ask terminal "message"
        about "one" next @?= ["main -> origin/main", "new commit, 1 path:", "  modified      a", "1 untracked file, not included"]
  , testCase "a2-ahead-clean" $ withSandbox $ \sandbox -> do
      ahead <- newRepo sandbox "ahead"
      synced <- newRepo sandbox "synced"
      write (repoPath ahead) "a" "two\n"
      commitAll sandbox (repoPath ahead) "local"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        about "ahead" text @?= ["main -> origin/main", "no new commit", "1 existing local commit"]
        about "synced" text @?= ["in sync with its upstream as last fetched"]
        before <- snapshot sandbox (repoPath synced)
        [(local, _)] <- heads sandbox [ahead]
        report <- confirmed terminal
        about "ahead" report @?= ["pushed 1 existing commit to origin/main"]
        about "synced" report @?= ["nothing to do"]
        heads sandbox [ahead] >>= (@?= [(local, Just local)])
        snapshot sandbox (repoPath synced) >>= assertUnchanged "synced" before
  , testCase "a2-no-upstream" $ withSandbox $ \sandbox -> do
      let lone = scanRoot sandbox </> "lone"
      createDirectory lone
      _ <- fixtureGit sandbox lone ["init", "-q"]
      write lone "a" "one\n"
      commitAll sandbox lone "first"
      write lone "a" "two\n"
      branch <- newRepo sandbox "branch"
      _ <- fixtureGit sandbox (repoPath branch) ["checkout", "-q", "-b", "new"]
      write (repoPath branch) "a" "two\n"
      other <- newRepo sandbox "other"
      write (repoPath other) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- mapM (snapshot sandbox) [lone, repoPath branch]
        text <- ask terminal "message"
        forM_ ["lone", "branch"] $ \name -> about name text @?= ["skipped: its branch has no upstream"]
        report <- confirmed terminal
        forM_ ["lone", "branch"] $ \name -> about name report @?= ["skipped: its branch has no upstream"]
        assertPublished sandbox other [("a", Modified)]
        after <- mapM (snapshot sandbox) [lone, repoPath branch]
        sequence_ (zipWith (assertUnchanged "a repository without upstream") before after)
  , testCase "chain-default" $ withSandbox $ \sandbox -> do
      repo <- conflictAhead sandbox "chain" []
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        filterBy terminal "n" "chain"
        act terminal "f"
        forM_ [return (), write (repoPath repo) "b" "edited\n"] $ \further -> do
          () <- further
          text <- untouched sandbox [repoPath repo] (ask terminal "message")
          about "chain" text @?= ["skipped: behind its upstream by 1 commit; pull first"]
          last text @?= "Nothing to publish. u = include untracked files, any other key = back: "
          untouched sandbox [repoPath repo] $ send terminal "y" >> waitFor terminal "Nothing was changed." >> menu terminal
  , testCase "chain-merge" $ chain [["pull.rebase", "false"]] "merge in progress (MERGE_HEAD)" ["merge", "--abort"]
  , testCase "chain-rebase" $ chain [["pull.rebase", "true"]] "rebase in progress (rebase-merge)" ["rebase", "--abort"]
  , testCase "chain-outside" $ withSandbox $ \sandbox -> do
      merging <- diverged sandbox [] "merging"
      picking <- diverged sandbox [] "picking"
      popping <- diverged sandbox [] "popping"
      done <- diverged sandbox [] "done"
      write popping "a" "stashed\n"
      _ <- fixtureGit sandbox popping ["stash", "-q"]
      write popping "a" "committed\n"
      commitAll sandbox popping "between"
      _ <- fixtureGit sandbox popping ["push", "-q"]
      fixtureGitFails sandbox merging ["merge", "other"]
      fixtureGitFails sandbox picking ["cherry-pick", "other~1"]
      fixtureGitFails sandbox popping ["stash", "pop"]
      fixtureGitFails sandbox done ["merge", "other"]
      resolve sandbox done
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        let all' = [merging, picking, popping, done]
            unresolved = "refused: 1 path with unresolved conflicts: a"
        text <- untouched sandbox all' (ask terminal "message")
        about "merging" text @?= [unresolved, "merge in progress (MERGE_HEAD)"]
        about "picking" text @?= [unresolved, "cherry-pick in progress (CHERRY_PICK_HEAD)"]
        about "popping" text @?= [unresolved]
        about "done" text @?= ["refused: merge in progress (MERGE_HEAD)"]
        send terminal "n" >> menu terminal
        mapM_ (resolve sandbox) [merging, picking, popping]
        next <- untouched sandbox all' (ask terminal "message")
        about "merging" next @?= ["refused: merge in progress (MERGE_HEAD)"]
        about "picking" next @?= ["refused: cherry-pick in progress (CHERRY_PICK_HEAD)"]
        -- Git keeps no record of a stash pop: resolved, it is a change like any other.
        about "popping" next @?= ["main -> origin/main", "new commit, 1 path:", "  modified      a"]
        before <- mapM (snapshot sandbox) [merging, picking, done]
        _ <- confirmed terminal
        committed sandbox popping >>= (@?= [("a", Modified)])
        after <- mapM (snapshot sandbox) [merging, picking, done]
        sequence_ (zipWith (assertUnchanged "a refused repository") before after)
  ]
  where
    scope sandbox = do
      one <- mixed sandbox "one"
      two <- newRepo sandbox "two"
      write (repoPath two) "c" "one\n"
      write (repoPath two) ".gitignore" "ignored\n"
      commitAll sandbox (repoPath two) "more"
      _ <- fixtureGit sandbox (repoPath two) ["push", "-q"]
      write (repoPath two) "a" "staged\n"
      _ <- fixtureGit sandbox (repoPath two) ["add", "a"]
      write (repoPath two) "b" "changed\n"
      removeFile (repoPath two </> "c")
      write (repoPath two) "new" "x"
      write (repoPath two) "ignored" "x"
      clean <- newRepo sandbox "clean"
      return (one, two, clean)

    resolve sandbox path = write path "a" "resolved\n" >> () <$ fixtureGit sandbox path ["add", "a"]

    chain settings operation abort = withSandbox $ \sandbox -> do
      repo <- conflictAhead sandbox "chain" settings
      let path = repoPath repo
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- remoteReferences sandbox (repoRemote repo)
        act terminal "p"
        text <- untouched sandbox [path] (ask terminal "message")
        about "chain" text @?= ["refused: 1 path with unresolved conflicts: a", operation]
        untouched sandbox [path] $ send terminal "y" >> waitFor terminal "Nothing was changed." >> menu terminal
        resolve sandbox path
        next <- untouched sandbox [path] (ask terminal "message")
        about "chain" next @?= ["refused: " <> operation]
        untouched sandbox [path] $ send terminal "y" >> waitFor terminal "Nothing was changed." >> menu terminal
        remoteReferences sandbox (repoRemote repo) >>= (@?= before)
        -- Without the unfinished operation, and level with the remote, the same repository publishes.
        _ <- fixtureGit sandbox path abort
        _ <- fixtureGit sandbox path ["reset", "-q", "--hard", "origin/main"]
        write path "b" "two\n"
        _ <- ask terminal "message"
        _ <- confirmed terminal
        assertPublished sandbox repo [("b", Modified)]

-- | One unpublished commit, and a conflicting one on the remote that has not been fetched.
conflictAhead :: Sandbox -> String -> [[String]] -> IO Repo
conflictAhead sandbox name settings = do
  repo <- newRepo sandbox name
  advanceRemote sandbox repo "theirs\n"
  write (repoPath repo) "a" "ours\n"
  commitAll sandbox (repoPath repo) "ours"
  forM_ settings $ \setting -> fixtureGit sandbox (repoPath repo) ("config" : setting)
  return repo

-- | An action of the menu that asks nothing.
act :: Terminal -> ByteString -> IO ()
act terminal key = do
  send terminal "a" >> waitFor terminal "(C)ommit & Push" >> waitKeyRead terminal
  send terminal key >> menu terminal

-- | Sets a text filter; the key chooses which.
filterBy :: Terminal -> ByteString -> ByteString -> IO ()
filterBy terminal key text = do
  send terminal "f" >> waitFor terminal "(N)ame" >> waitKeyRead terminal
  let label = case key of { "n" -> "Name: "; "b" -> "Branch: "; _ -> "Tag: " }
  send terminal key >> waitFor terminal label >> waitKeyRead terminal
  forM_ (B.inits text) $ \typed -> unless (B.null typed) $ do
    send terminal (B.singleton (B.last typed))
    waitFor terminal (label <> typed) >> waitKeyRead terminal
  send terminal "\r" >> menu terminal

typeAheadTests :: TestTree
typeAheadTests = testGroup "h5-type-ahead"
  [ testCase "busy Manual and its refresh stop at the main menu; fresh consent still works" $
      withSandbox $ \sandbox -> do
        repo <- mixed sandbox "repo"
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          before <- snapshot sandbox (repoPath repo)
          let hold = sandboxRoot sandbox </> "hold-manual"
          writeFile hold ""
          holdCommand sandbox "status"
          promptBy terminal [("a", "(M)anual"), ("m", "Command:")]
          send terminal ("echo > ../../manual-runs; while [ -e " <> C.pack hold <> " ]; do sleep 0.02; done\r")
          _ <- eventually "the manual command" $ appeared (sandboxRoot sandbox </> "manual-runs")
          send terminal "qacmessage\ry"
          removeFile hold
          _ <- waitHeld sandbox "status" 1
          send terminal "qacmessage\ry\r"
          releaseCommand sandbox "status"
          waitFor terminal "(Q)uit"
          waitKeySign terminal
          send terminal "a"
          waitFor terminal "(C)ommit & Push"
          waitKeyRead terminal
          send terminal "c"
          waitFor terminal "Message:"
          waitLineRead terminal
          send terminal "message\ry\r"
          _ <- question terminal
          snapshot sandbox (repoPath repo) >>= assertUnchanged "the repository before fresh consent" before
          _ <- confirmed terminal
          assertPublished sandbox repo [("a", Modified), ("b", Modified)]
  , testCase "the same keys in one burst before the program reads" $ typedAhead $ \_ terminal ->
      send terminal "acmessage\ry"
  , testCase "a key left over in the program's buffer does not reach the main menu after a cancel" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- snapshot sandbox (repoPath repo)
        -- One burst: the first read takes all of it into the buffer. The q would end the program.
        send terminal "acmessage\rq"
        _ <- question terminal
        send terminal "n"
        waitFor terminal "Commit & Push cancelled. Nothing was changed."
        menu terminal
        quietFor terminal 300
        takesKeys terminal
        snapshot sandbox (repoPath repo) >>= assertUnchanged "the repository" before
  , testCase "y while the repositories are read" $ typedAhead (whileReading "y")
  , testCase "y and Enter while the repositories are read" $ typedAhead (whileReading "y\r")
  , testCase "the switch and y in one write: the second question is asked anew" $ typedAhead $ \sandbox terminal -> do
      _ <- ask terminal "message"
      before <- snapshot sandbox (scanRoot sandbox </> "repo")
      send terminal "uy"
      waitFor terminal "untracked files included? y = yes"
      quietFor terminal 400
      snapshot sandbox (scanRoot sandbox </> "repo") >>= assertUnchanged "the repository, by a y from before the question," before
      waitKeyRead terminal
      send terminal "u"
  , testCase "the switch while the repositories are read" $ typedAhead (whileReading "u")
  , testCase "a y sent at the sign of readiness, without delay, publishes every time" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        forM_ [1 .. 8 :: Int] $ \n -> do
          write (repoPath repo) "a" (C.pack (show n))
          promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
          send terminal "message\r"
          waitFor terminal "any other key = cancel: "
          waitKeySign terminal
          _ <- confirmed terminal
          assertPublished sandbox repo [("a", Modified)]
  ]
  where
    whileReading keys sandbox terminal = do
      promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
      holdCommand sandbox "status"
      send terminal "message\r"
      _ <- waitHeld sandbox "status" 1
      send terminal keys
      releaseCommand sandbox "status"

    -- After the early keys the question is there, for tracked files only, and nothing answers it; a fresh y does.
    typedAhead early = withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- snapshot sandbox (repoPath repo)
        () <- early sandbox terminal
        waitFor terminal "tracked files only? y = yes"
        quietFor terminal 400
        text <- C.lines <$> screen terminal
        assertBool (show text) (not (null text) && "Publish 1 repository, tracked files only?" `B.isPrefixOf` last text)
        snapshot sandbox (repoPath repo) >>= assertUnchanged "the repository" before
        _ <- confirmed terminal
        assertPublished sandbox repo [("a", Modified), ("b", Modified)]

-- | Which repositories: the ones that were shown, and no other.
targetTests :: TestTree
targetTests = testGroup "targets"
  [ testCase "repositories hidden by a filter are neither shown nor changed" $ withSandbox $ \sandbox -> do
      [kept, hidden, clean] <- mapM (newRepo sandbox) ["kept", "hidden", "clean"]
      forM_ [kept, hidden] $ \repo -> write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- mapM (snapshot sandbox . repoPath) [hidden, clean]
        send terminal "f" >> waitFor terminal "(D)irty" >> waitKeyRead terminal
        send terminal "d" >> menu terminal
        dirtyOnly <- ask terminal "message"
        [name | name <- ["kept", "hidden", "clean"], "  " <> name `elem` dirtyOnly] @?= ["kept", "hidden"]
        send terminal "n" >> menu terminal
        filterBy terminal "n" "kept"
        text <- ask terminal "message"
        [name | name <- ["kept", "hidden", "clean"], "  " <> name `elem` text] @?= ["kept"]
        report <- confirmed terminal
        [name | name <- ["kept", "hidden", "clean"], "  " <> name `elem` report] @?= ["kept"]
        assertPublished sandbox kept [("a", Modified)]
        after <- mapM (snapshot sandbox . repoPath) [hidden, clean]
        sequence_ (zipWith (assertUnchanged "a hidden repository") before after)
  , testCase "a repository the preview left alone stays alone, whatever it becomes" $ withSandbox $ \sandbox -> do
      [busy, idle, later] <- mapM (newRepo sandbox) ["busy", "idle", "later"]
      write (repoPath busy) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        assertBool (show text) ("Publish 1 repository, " `B.isPrefixOf` last text)
        -- One becomes publishable before the answer, one while another repository is being published.
        write (repoPath idle) "a" "two\n"
        holdCommand sandbox "commit"
        send terminal "y"
        _ <- waitHeld sandbox "commit" 1
        write (repoPath later) "a" "two\n"
        before <- mapM (snapshot sandbox . repoPath) [idle, later]
        releaseCommand sandbox "commit"
        report <- reported terminal
        map (`about` report) ["idle", "later"] @?= [["nothing to do"], ["nothing to do"]]
        after <- mapM (snapshot sandbox . repoPath) [idle, later]
        sequence_ (zipWith (assertUnchanged "an unplanned repository") before after)
        assertPublished sandbox busy [("a", Modified)]
  , testCase "two repositories with the same directory name are told apart" $ withSandbox $ \sandbox -> do
      repos <- mapM (newRepo sandbox) ["x/app", "y/app"]
      write (repoPath (head' repos)) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        about "x/app" text @?= ["main -> origin/main", "new commit, 1 path:", "  modified      a"]
        about "y/app" text @?= ["in sync with its upstream as last fetched"]
  , testCase "a scan root that is the only repository, reached through a symbolic link" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "only"
      write (repoPath repo) "a" "two\n"
      let link = sandboxRoot sandbox </> "link"
      createSymbolicLink (repoPath repo) link
      withProductOn sandbox [] link [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        about "link (the scan root itself)" text @?= ["main -> origin/main", "new commit, 1 path:", "  modified      a"]
        _ <- confirmed terminal
        assertPublished sandbox repo [("a", Modified)]
  , testCase "a directory whose .git is no repository, inside another repository" $ withSandbox $ \sandbox -> do
      outer <- newRepo sandbox "outer"
      write (repoPath outer) "a" "two\n"
      createDirectoryIfMissing True (repoPath outer </> "inner" </> "tool" </> ".git")
      withProductOn sandbox [] (repoPath outer </> "inner") [] $ \terminal -> do
        menu terminal
        text <- untouched sandbox [repoPath outer] (ask terminal "message")
        case about "tool" text of
          [line] -> assertBool (show line) ("refused: not a repository of its own; Git finds the one at " `B.isPrefixOf` line)
          other  -> assertFailure (show other)
        untouched sandbox [repoPath outer] $ send terminal "y" >> waitFor terminal "Nothing was changed." >> menu terminal
  , testCase "a variable that names another repository" $ withSandbox $ \sandbox -> do
      shown <- newRepo sandbox "work-here"
      let elsewhere = sandboxRoot sandbox </> "elsewhere" </> "named"
      _ <- cloneOf sandbox (repoRemote shown) elsewhere
      write elsewhere "b" "do not publish\n"
      write (repoPath shown) "a" "two\n"
      before <- snapshot sandbox elsewhere
      withProductOn sandbox [("GIT_DIR", elsewhere </> ".git"), ("GIT_WORK_TREE", elsewhere)] (scanRoot sandbox) [] $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        _ <- confirmed terminal
        assertPublished sandbox shown [("a", Modified)]
      after <- fixtureGit sandbox elsewhere ["rev-parse", "HEAD"]
      fixtureGit sandbox elsewhere ["status", "--porcelain"] >>= (@?= " M b")
      fixtureGit sandbox (repoPath shown) ["rev-parse", "HEAD~1"] >>= (@?= after)
      differences before <$> snapshot sandbox elsewhere >>= \changed ->
        assertBool (unlines changed) (all ("remote " `isPrefixOf`) changed)
  ]
  where head' = foldr const (Repo "" "")

previewTests :: TestTree
previewTests = testGroup "preview"
  [ testCase "a repository with changes and existing commits; more paths than fit on a screen" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      let path = repoPath repo
          names = [C.pack ("many/file-" ++ replicate (3 - length (show n)) '0' ++ show n) | n <- [1 .. 150 :: Int]]
      forM_ [1, 2 :: Int] $ \n -> write path "a" (C.pack (show n)) >> commitAll sandbox path "local"
      forM_ names $ \name -> write path (C.unpack name) "x"
      _ <- fixtureGit sandbox path ["add", "many"]
      forM_ ["u1", "deep/u2", "deep/er/u3"] $ \name -> write path name "x"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        about "repo" text @?= ["main -> origin/main", "new commit, 150 paths:"] ++ map ("  added         " <>) names
          ++ ["2 existing local commits, published with it", "3 untracked files, not included"]
        report <- confirmed terminal
        case about "repo" report of
          [line] -> assertBool (show line) (" and pushed to origin/main, with 2 existing commits" `B.isSuffixOf` line)
          other  -> assertFailure (show other)
  , testCase "an untracked directory is named file by file, and one more file in it stops the publish" $ withSandbox $ \sandbox -> do
      [first, second] <- mapM (newRepo sandbox) ["first", "second"]
      forM_ [first, second] $ \repo -> do
        write (repoPath repo) "deep/one" "x"
        write (repoPath repo) "deep/er/two" "x"
      withProduct sandbox ["--jobs", "1"] $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        send terminal "u"
        text <- question terminal
        forM_ ["first", "second"] $ \name -> about name text @?=
          ["main -> origin/main", "new commit, 2 paths:", "  added         deep/er/two  (untracked)", "  added         deep/one  (untracked)"]
        holdCommand sandbox "commit"
        send terminal "y"
        [held] <- waitHeld sandbox "commit" 1
        let waiting = if held == repoPath first then second else first
            waitingName = if held == repoPath first then "second" else "first"
        write (repoPath waiting) "deep/three" "x"
        before <- snapshot sandbox (repoPath waiting)
        releaseCommand sandbox "commit"
        report <- reported terminal
        about waitingName report @?=
          ["refused: changed since the preview, nothing was done", "  now also: added         deep/three  (untracked)"]
        snapshot sandbox (repoPath waiting) >>= assertUnchanged "the refused repository" before
  , testCase "push addresses are shown only where they differ, without passwords, and what a hook prints is harmless" $ withSandbox $ \sandbox -> do
      [plainOne, special] <- mapM (newRepo sandbox) ["plain", "special"]
      let address = "file://me:s3cret@localhost" ++ repoRemote special
      _ <- fixtureGit sandbox (repoPath special) ["config", "remote.origin.pushurl", address]
      writeHook (repoPath special </> ".git") "pre-push" ["printf 'going to %s \\033[2J\\033[31mred\\n' \"$2\" >&2", "exit 1"]
      forM_ [plainOne, special] $ \repo -> write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        about "plain" text @?= ["main -> origin/main", "new commit, 1 path:", "  modified      a"]
        about "special" text @?=
          [ "main -> origin/main", "pushes to: file://me:***@localhost" <> C.pack (repoRemote special)
          , "new commit, 1 path:", "  modified      a" ]
        report <- confirmed terminal
        let said = about "special" report
        assertBool (show said) (any ("  going to file://me:***@localhost" `B.isPrefixOf`) said)
        assertBool (show said) (any ("\\x1b[2J\\x1b[31mred" `B.isInfixOf`) said)
        everything <- transcript terminal
        assertBool "the password is on the screen" (not ("s3cret" `B.isInfixOf` everything))
        assertBool "a raw escape is on the screen" (not ("\ESC[2J\ESC[31mred" `B.isInfixOf` everything))
        -- Without the hook the address works.
        removeFile (repoPath special </> ".git" </> "hooks" </> "pre-push")
        _ <- ask terminal "message"
        _ <- confirmed terminal
        assertPublished sandbox special [("a", Modified)]
  , testCase "names cannot act on the terminal" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "caf\233" "x"
      write (repoPath repo) "a\ESC[2Jb" "x"
      _ <- fixtureGit sandbox (repoPath repo) ["add", "-A"]
      withProductOn sandbox [("LC_ALL", "en_US.UTF-8")] (scanRoot sandbox) [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        about "repo" text @?=
          ["main -> origin/main", "new commit, 2 paths:", "  added         \"a\\x1b[2Jb\"", "  added         caf\195\169"]
  ]

-- | From the yes to the report.
runTests :: TestTree
runTests = testGroup "run"
  [ testCase "several repositories in mixed states, one of them refused" $ withSandbox $ \sandbox -> do
      [changed, ahead, both, synced] <- mapM (newRepo sandbox) ["changed", "ahead", "both", "synced"]
      merging <- diverged sandbox [] "merging"
      fixtureGitFails sandbox merging ["merge", "other"]
      forM_ [ahead, both] $ \repo -> write (repoPath repo) "b" "two\n" >> commitAll sandbox (repoPath repo) "local"
      forM_ [changed, both] $ \repo -> write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- mapM (snapshot sandbox) [merging, repoPath synced]
        text <- ask terminal "message"
        assertBool (show text) ("Publish 3 repositories, " `B.isPrefixOf` last text)
        report <- confirmed terminal
        map (length . (`about` report)) ["changed", "ahead", "both", "synced", "merging"] @?= [1, 1, 1, 1, 2]
        state <- heads sandbox [changed, ahead, both]
        forM_ state $ \(local, remote) -> remote @?= Just local
        mapM (committed sandbox . repoPath) [changed, both] >>= (@?= [[("a", Modified)], [("a", Modified)]])
        after <- mapM (snapshot sandbox) [merging, repoPath synced]
        sequence_ (zipWith (assertUnchanged "an unplanned repository") before after)
  , testCase "each repository is looked at again when its turn comes, not all at once after the yes" $ withSandbox $ \sandbox -> do
      repos <- mapM (mixed sandbox) ["repo-" ++ show n | n <- [0 .. length alterations]]
      withProduct sandbox ["--jobs", "1"] $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        send terminal "u"
        text <- question terminal
        assertBool (show (last text)) ("Publish 10 repositories, " `B.isPrefixOf` last text)
        holdCommand sandbox "commit"
        send terminal "y"
        [held] <- waitHeld sandbox "commit" 1
        let waiting = zip alterations [repo | repo <- repos, repoPath repo /= held]
        length waiting @?= length alterations
        forM_ waiting $ \((_, _, change, _), repo) -> change sandbox repo
        before <- mapM (snapshot sandbox . repoPath . snd) waiting
        releaseCommand sandbox "commit"
        report <- reported terminal
        after <- mapM (snapshot sandbox . repoPath . snd) waiting
        forM_ (zip3 waiting before after) $ \(((name, _, _, _), repo), old, new) -> do
          assertUnchanged name old new
          (name, take 1 (about (C.pack (takeFileName (repoPath repo))) report))
            @?= (name, ["refused: changed since the preview, nothing was done"])
        forM_ [repo | repo <- repos, repoPath repo == held] $ \repo ->
          assertPublished sandbox repo [("a", Modified), ("b", Modified), ("new", Added)]
  , testCase "the report outlives the keys typed during the run and goes with the next one" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        holdCommand sandbox "commit"
        send terminal "y"
        _ <- waitHeld sandbox "commit" 1
        waitForAll terminal ["Committing and pushing ...", "run"]
        send terminal "xxfx\ruq"
        releaseCommand sandbox "commit"
        waitForAll terminal ["Commit & Push:", "(Q)uit"]
        quietFor terminal 400
        report <- reportOn terminal
        length (about "repo" report) @?= 1
        waitKeyRead terminal
        send terminal "x" >> menu terminal
        reportOn terminal >>= (@?= [])
  , testCase "a push that fails is reported, and the other repository is published" $ withSandbox $ \sandbox -> do
      [good, bad] <- mapM (newRepo sandbox) ["good", "bad"]
      writeHook (repoRemote bad) "pre-receive" ["echo not today >&2", "exit 1"]
      forM_ [good, bad] $ \repo -> write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- remoteReferences sandbox (repoRemote bad)
        _ <- ask terminal "message"
        report <- confirmed terminal
        assertPublished sandbox good [("a", Modified)]
        new <- fixtureGit sandbox (repoPath bad) ["rev-parse", "HEAD"]
        let said = about "bad" report
        take 2 said @?= ["committed " <> B.take 10 new <> ", but NOT pushed; the commit is kept", "  the push was not completed"]
        assertBool (show said) (any ("not today" `B.isInfixOf`) said)
        last said @?= "  the branch is 1 commit ahead of origin/main"
        remoteReferences sandbox (repoRemote bad) >>= (@?= before)
        next <- ask terminal "message"
        about "bad" next @?= ["main -> origin/main", "no new commit", "1 existing local commit"]
  , testCase "a commit a hook rejects is reported, with nothing changed" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      writeHook (repoPath repo </> ".git") "pre-commit" ["echo style >&2", "exit 1"]
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- snapshot sandbox (repoPath repo)
        _ <- ask terminal "message"
        send terminal "u"
        _ <- question terminal
        report <- confirmed terminal
        about "repo" report @?= ["commit not created: style"]
        snapshot sandbox (repoPath repo) >>= assertUnchanged "the repository" before
  , testCase "Git and its hooks get no terminal as standard input; reading it ends at once" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "a" "two\n"
      write (repoPath repo) "new" "x"
      writeHook (repoPath repo </> ".git") "pre-commit" ["cat > '" ++ sandboxRoot sandbox </> "read-by-hook" ++ "'"]
      let given = sandboxRoot sandbox </> "given-the-terminal"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        send terminal "u"
        _ <- question terminal
        _ <- confirmed terminal
        assertPublished sandbox repo [("a", Modified), ("new", Added)]
        B.readFile (sandboxRoot sandbox </> "read-by-hook") >>= (@?= "")
        doesFileExist given >>= (@?= False)
        -- The stand-in does notice a terminal: the fetch action still hands it on.
        act terminal "f"
        B.readFile given >>= (@?= "fetch\n")
  , testCase "a message and a directory full of shell syntax" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "it's \"my\" $(touch dir) repo"
      let message = "$(touch one) `touch two` \"three\" 'four'; touch five & #6 \\n %s"
      write (repoPath repo) "a" "two\n"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        _ <- ask terminal message
        _ <- confirmed terminal
        fixtureGit sandbox (repoPath repo) ["log", "-1", "--format=%B"] >>= (@?= message <> "\n")
        assertPublished sandbox repo [("a", Modified)]
      names <- listDirectory (repoPath repo)
      sort names @?= [".git", "a", "b"]
      forM_ [scanRoot sandbox, sandboxRoot sandbox] $ \place -> do
        found <- listDirectory place
        [name | name <- found, name `elem` ["one", "two", "five", "dir"]] @?= []
  , testCase "RepoConductor is killed while a hook holds a commit with untracked files" $ stopped killIt $ \sandbox repo before -> do
      hookEnded (repoPath repo)
      leftNamed sandbox (repoPath repo) before
  , testCase "Ctrl-C while a hook holds a commit with untracked files" $ stopped interruptIt $ \sandbox repo before -> do
      leftNamed sandbox (repoPath repo) before
      -- A hook that had survived would go on now and leave its mark; so wait until its process is gone.
      letGo sandbox
      hookGone (repoPath repo)
      ended <- doesFileExist (repoPath repo </> ".git" </> "hook-ended")
      assertBool "the hook survived the interrupt" (not ended)
  ]
  where
    -- The hook goes on after RepoConductor is gone, because the shell that started it keeps the terminal.
    killIt sandbox terminal = do
      pid <- read <$> readFile (sandboxRoot sandbox </> "pid")
      signalProcess sigKILL (fromInteger pid)
      waitFor terminal "[back in the shell]"
      letGo sandbox
      hookEnded (scanRoot sandbox </> "repo")
    interruptIt _ terminal = interrupt terminal >> waitFor terminal "[back in the shell]"

    -- What is left in the index must be named by the next preview, in a new RepoConductor.
    stopped :: (Sandbox -> Terminal -> IO ()) -> (Sandbox -> Repo -> CommitId -> IO ()) -> Assertion
    stopped stop check = withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      holdingHook sandbox (repoPath repo) "exit 1"
      before <- fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD"]
      underShell sandbox $ \terminal -> do
        menu terminal
        _ <- ask terminal "message"
        send terminal "u"
        _ <- question terminal
        send terminal "y"
        hookStarted (repoPath repo)
        () <- stop sandbox terminal
        -- While the shell still has the terminal: closing it would end a surviving hook, too.
        check sandbox repo before
      heads sandbox [repo] >>= (@?= [(before, Just before)])
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        text <- ask terminal "message"
        about "repo" text @?=
          ["main -> origin/main", "new commit, 3 paths:", "  modified      a", "  modified      b", "  added         new"]

routeTests :: TestTree
routeTests = testCase "the manual command git commit-and-push is a shell command like any other" $ withSandbox $ \sandbox -> do
  repo <- newRepo sandbox "repo"
  let path = repoPath repo
  write path "a" "two\n"
  withProduct sandbox [] $ \terminal -> do
    menu terminal
    before <- snapshot sandbox path
    promptBy terminal [("a", "(M)anual"), ("m", "Command:")]
    send terminal "git commit-and-push x; echo > ../../the-shell-ran\r"
    menu terminal
    there <- doesFileExist (sandboxRoot sandbox </> "the-shell-ran")
    assertBool "the text did not go to the shell" there
    snapshot sandbox path >>= assertUnchanged "the repository" before
  calls <- map callArguments <$> recordedCalls sandbox
  [call | call <- calls, any (`elem` ["add", "commit", "push"]) call] @?= []

-- | The other actions, on Git's state and on the final frame.
unchangedTests :: TestTree
unchangedTests = testCase "fetch, pull, switch, manual, tags, filters and update do what they did" $ withSandbox $ \sandbox -> do
  [alpha, beta] <- mapM (newRepo sandbox) ["alpha", "beta"]
  _ <- fixtureGit sandbox (repoPath beta) ["branch", "side"]
  _ <- fixtureGit sandbox (repoPath alpha) ["branch", "side"]
  advanceRemote sandbox alpha "theirs\n"
  withProduct sandbox [] $ \terminal -> do
    let row name = do
          text <- C.lines <$> screen terminal
          return (map C.words [line | line <- text, take 1 (C.words line) == [name]])
        rows = (,) <$> row "alpha" <*> row "beta"
    menu terminal
    rows >>= (@?= ([["alpha", "main", "ok"]], [["beta", "main", "ok"]]))
    act terminal "f"
    rows >>= (@?= ([["alpha", "main", "1"]], [["beta", "main", "ok"]]))
    act terminal "p"
    rows >>= (@?= ([["alpha", "main", "ok"]], [["beta", "main", "ok"]]))
    B.readFile (repoPath alpha </> "a") >>= (@?= "theirs\n")
    promptBy terminal [("a", "(S)witch"), ("s", "Branch:")]
    send terminal "side\r" >> menu terminal
    rows >>= (@?= ([["alpha", "side", "ok"]], [["beta", "side", "ok"]]))
    fixtureGit sandbox (repoPath beta) ["symbolic-ref", "HEAD"] >>= (@?= "refs/heads/side")
    filterBy terminal "n" "!beta alp"
    rows >>= (@?= ([["alpha", "side", "ok"]], []))
    promptBy terminal [("a", "(M)anual"), ("m", "Command:")]
    send terminal "echo x > made\r" >> menu terminal
    mapM (\repo -> doesFileExist (repoPath repo </> "made")) [alpha, beta] >>= (@?= [True, False])
    send terminal "u" >> menu terminal
    rows >>= (@?= ([["alpha", "side", "1"]], []))
    promptBy terminal [("t", "(A)dd"), ("a", "Tag:")]
    send terminal "work\r" >> menu terminal
    clearFilters terminal
    rows >>= (@?= ([["alpha", "side", "1", "work"]], [["beta", "side", "ok"]]))
    filterBy terminal "t" "work"
    rows >>= (@?= ([["alpha", "side", "1", "work"]], []))
    clearFilters terminal
    promptBy terminal [("t", "(A)dd"), ("a", "Tag:")]
    send terminal "all\r" >> menu terminal
    promptBy terminal [("t", "(A)dd"), ("r", "Tag:")]
    send terminal "work\r" >> menu terminal
    rows >>= (@?= ([["alpha", "side", "1", "all"]], [["beta", "side", "ok", "all"]]))
    filterBy terminal "b" "side"
    send terminal "t" >> waitFor terminal "(C)lear" >> waitKeyRead terminal
    send terminal "c" >> menu terminal
    rows >>= (@?= ([["alpha", "side", "1"]], [["beta", "side", "ok"]]))
    send terminal "f" >> waitFor terminal "(D)irty" >> waitKeyRead terminal
    send terminal "d" >> menu terminal
    rows >>= (@?= ([["alpha", "side", "1"]], []))
    send terminal "q"
    waitExit terminal >>= (@?= ExitSuccess)
  where
    clearFilters terminal = do
      send terminal "f" >> waitFor terminal "(A)ll" >> waitKeyRead terminal
      send terminal "a" >> menu terminal
