{-# LANGUAGE OverloadedStrings #-}

-- | An action that ends by signal and an interrupted dashboard are
-- different events. Observe each with a waiting worktree in the batch.
module InterruptTests (interruptTests) where

import Control.Exception (IOException, finally, onException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import System.Directory (createDirectory, doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (ProcessID)
import System.Timeout (timeout)
import Fixtures (appeared)
import Sandbox
import Terminal
import TerminalTests (ask, confirmed, menu, productExecutable, readDetails, refreshes, rowOf, settled, withProductOn)
import Test.Tasty
import Test.Tasty.HUnit

interruptTests :: TestTree
interruptTests = testGroup "Git interruption"
  [ testCase "a signalled Pull leaves the next worktree eligible" $ withSandbox childFailure
  , testCase "Ctrl-C stops both foreground commits and never admits the queued one" $ withSandbox batchFailure
  , testCase "a failed push is not over before the receiver it left behind" $ withSandbox (leftBehind True)
  , testCase "a receiver that stays ends the batch and is not stopped" $ withSandbox (leftBehind False)
  , testCase "a failed Fetch that leaves a process in its group ends the batch with its report" $ withSandbox (stranger True)
  , testCase "a successful Fetch leaves such a process alone" $ withSandbox (stranger False)
  ]

-- | The receiver is Git's own, and the push goes to a branch of a repository that is selected as well. Only the reply
-- to the sender is damaged. So the sender fails while its receiver is still in a hook and has the ref to move.
leftBehind :: Bool -> Sandbox -> Assertion
leftBehind settles box = do
  sender <- newRepo box "a"
  receiver <- newRepo box "b"
  other <- newRepo box "c"
  program <- productExecutable
  let src = repoPath sender
      dst = repoPath receiver
      far = repoPath other
      root = sandboxRoot box
      git = fixtureGit box
      tool name = writeProgram (root </> "bin" </> name)
      waiting file = "n=0; while [ ! -f \"$root/" ++ file ++ "\" ] && [ $n -lt 1500 ]; do n=$((n+1)); sleep .02; done"
      environment = productEnvironment box
      report = root </> "said"
      launch = "stty rows 50 cols 150; \"$@\" 2> " ++ show report ++ "; echo \"ended $?\"; IFS= read -r line"
      release = writeFile (root </> "release") ""
      state = mapM (\path -> (,) <$> git path ["rev-parse","HEAD"] <*> git path ["status","--porcelain"]) [dst,far]
      topic = git dst ["rev-parse","topic"]
  void $ git src ["remote","add","peer",dst]
  void $ git src ["push","-q","--set-upstream","peer","main:refs/heads/topic"]
  void $ git src ["config","push.default","upstream"]
  void $ git src ["config","remote.peer.receivepack","damaged"]
  tool "damaged" ["#!/bin/sh", "root=$HOME/..", "\"$root/bin/real-git\" receive-pack \"$@\" | \"$root/bin/cut-off\""]
  tool "cut-off" [ "#!/bin/sh", "root=$HOME/.."
    , "while :; do", "  size=$(dd bs=1 count=4 2>/dev/null); printf %s \"$size\"; [ \"$size\" != 0000 ] || break"
    , "  dd bs=1 count=$((0x$size - 4)) 2>/dev/null; done"
    , waiting "held", "printf zzzz; exec cat >/dev/null" ]
  writeHook (dst </> ".git") "update" ["root=$HOME/..", ": > \"$root/held\"", waiting "release", "echo 'receiver done' >> \"$root/order\""]
  -- The independent commit is held as well, and has to be stopped if the batch cannot go on.
  unless settles $ writeHook (far </> ".git") "pre-commit" ["root=$HOME/..", ": > \"$root/far\"", waiting "never"]
  installGitWrapper box
    [ "if [ -f \"$root/armed\" ]; then echo \"${PWD##*/} $1\" >> \"$root/order\"; fi"
    , "if [ \"$1\" = push ] && [ \"${PWD##*/}\" = a ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\"; status=$?; : > \"$root/failed\"; exit \"$status\"; fi" ]
  forM_ [src,dst,far] $ \path -> write path "a" "changed\n"
  before <- topic
  untouched <- state
  requireSafeRepositories box environment (scanRoot box)
  flip finally (release >> writeFile (root </> "never") "") $
    onTerminal environment root "/bin/sh" (["-c",launch,"sh",program,"--path",scanRoot box] ++ options) $ \terminal -> do
      menu terminal
      preview <- ask terminal "held"
      assertBool (show preview) ("Will be changed (3):" `elem` preview)
      writeFile (root </> "armed") ""
      send terminal "y"
      marker terminal (root </> "failed")
      topic >>= (@?= before)
      if settles then do
        -- Longer than the pipes are waited for, and well within the time for the receiver.
        quietFor terminal 700
        release
        menu terminal
        moved <- topic
        assertBool "the receiver did not go on after its sender" (moved /= before)
        settled terminal ["a | Commit & Push | err"]
        order <- C.lines <$> B.readFile (root </> "order")
        let steps = dropWhile (/= "a push") order
            others = filter (\step -> step == "receiver done" || "b " `B.isPrefixOf` step) steps
        -- Not even a question may be asked there before. A commit alone would come too late to show an early start.
        take 1 others @?= ["receiver done"]
        filter (`elem` ["b commit","b push"]) others @?= ["b commit","b push"]
        forM_ [dst,far] $ \path -> do
          new <- git path ["rev-parse","HEAD"]
          git path ["rev-parse","origin/main"] >>= (@?= new)
        send terminal "q"
        waitFor terminal "ended 0"
      else do
        marker terminal (root </> "far")
        waitFor terminal "ended 1"
        topic >>= (@?= before)
        said <- B.readFile report
        forM_ [ "RepoConductor stops here. It cannot tell whether a process that Git started is still writing"
              , "push failed, remote state unknown", "bad line length character: zzzz"
              , "publication not started: the batch had to stop"
              , "commit outcome unknown, no push", "interrupted, because the batch had to stop" ] $ \text ->
          assertBool (C.unpack said) (text `B.isInfixOf` said)
        order <- C.lines <$> B.readFile (root </> "order")
        filter ("b " `B.isPrefixOf`) order @?= []
        state >>= (@?= untouched)
        -- It was still able to write, so the batch was right to stop. And nobody had stopped it.
        release
        eventually "the receiver's own end" $ (\now -> if now /= before then Just () else Nothing) <$> topic
      waitLineRead terminal
      echoing terminal >>= (@?= True)
      send terminal "\r"

-- | A process that nobody can explain, next to a Fetch that really worked before it reported a failure or a success.
stranger :: Bool -> Sandbox -> Assertion
stranger failing box = do
  repo <- newRepo box "one"
  program <- productExecutable
  advanceRemote box repo "new\n"
  let path = repoPath repo
      root = sandboxRoot box
      environment = productEnvironment box
      launch = "stty rows 40 cols 150; \"$@\" 2> \"$HOME/../said\"; echo \"ended $?\"; IFS= read -r line"
  installGitWrapper box
    [ "if [ \"$1\" = fetch ]; then \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  ( n=0; while [ ! -f \"$root/release\" ] && [ $n -lt 1000 ]; do n=$((n+1)); sleep .02; done; : > \"$root/over\" ) >/dev/null 2>&1 &"
    , if failing then "  echo 'fatal: late' >&2; exit 71; fi" else "  exit 0; fi" ]
  requireSafeRepositories box environment (scanRoot box)
  flip finally (writeFile (root </> "release") "") $
    onTerminal environment root "/bin/sh" ["-c",launch,"sh",program,"--path",scanRoot box,"--no-startup-refresh"] $ \terminal -> do
      menu terminal
      send terminal "a" >> waitFor terminal "(F)etch" >> waitKeyRead terminal
      send terminal "f"
      if failing then do
        waitFor terminal "ended 1"
        said <- B.readFile (root </> "said")
        forM_ ["RepoConductor stops here. It cannot tell whether","one | Fetch | err","fatal: late","Exited with status 71"] $ \text ->
          assertBool (C.unpack said) (text `B.isInfixOf` said)
      else menu terminal >> rowOf terminal "one" >>= (@?= ["one","main","behind","1"]) . take 4 >> send terminal "q" >> waitFor terminal "ended 0"
      new <- fixtureGit box (repoRemote repo) ["rev-parse","main"]
      fixtureGit box path ["rev-parse","origin/main"] >>= (@?= new)
      doesFileExist (root </> "over") >>= (@?= False)
      writeFile (root </> "release") ""
      eventually "the process that was left alone" $ (\there -> if there then Just () else Nothing) <$> doesFileExist (root </> "over")
      waitLineRead terminal
      send terminal "\r"

-- The first two names share refs. The third is independent.
three :: Sandbox -> IO (Repo, FilePath, Repo)
three box = do
  first <- newRepo box "a1"
  other <- newRepo box "b"
  let second = scanRoot box </> "a2"
  _ <- fixtureGit box (repoPath first) ["worktree", "add", "-q", "-b", "second", "--track", second, "origin/main"]
  return (first, second, other)

options :: [String]
options = ["--jobs", "2", "--no-startup-refresh"]

-- Keep draining the PTY while waiting for an independently recorded event.
marker :: Terminal -> FilePath -> Assertion
marker terminal file = eventually file $ quietFor terminal 2 >> appeared file

-- A failed assertion must not leave the held operation waiting when the
-- terminal driver closes. Give the dashboard a chance to reap its children
-- first. A shell around the dashboard also watches this abort marker.
during :: FilePath -> Terminal -> Assertion -> Assertion
during root terminal action = action `onException` do
  writeFile (root </> "abort") ""
  running <- ownedProgram terminal
  forM_ running $ \_ -> do
    void (try (interrupt terminal) :: IO (Either IOException ()))
    void (timeout 6000000 (waitExit terminal))

liveRows :: Terminal -> B.ByteString -> Assertion
liveRows terminal other = eventually "running, queued and independent jobs in one frame" $ do
  quietFor terminal 5
  frame <- screen terminal
  let rows = map C.words (takeWhile (not . B.null) (drop 6 (C.lines frame)))
      matches (n, name, state) = any (\row -> take 2 row == [n,name] && take 1 (reverse row) == [state]) rows
  return (if all matches [("1", "a1", "run"), ("2", "a2", "wait"), ("3", "b", other)] then Just () else Nothing)

-- Only the wrapper itself sends a signal. Both the failed path and the
-- independent one have completed real pulls before the signal is released.
childFailure :: Sandbox -> Assertion
childFailure box = do
  (first, second, other) <- three box
  let root = sandboxRoot box
      targets = [repoPath first, second, repoPath other]
      headOf path = fixtureGit box path ["rev-parse", "HEAD"]
      release = writeFile (root </> "release") ""
  old <- headOf second
  advanceRemote box first "shared update\n"
  advanceRemote box other "independent update\n"
  shared <- headOf (repoRemote first)
  independent <- headOf (repoRemote other)
  assertBool "the pulls must have new work" (shared /= old && independent /= old)
  installGitWrapper box
    [ "if test \"$1\" = pull; then"
    , "  name=${PWD##*/}"
    , "  echo \"$$\" > \"$root/$name.pid\""
    , "  wait_for() {"
    , "    n=0; while [ ! -f \"$root/$1\" ]; do"
    , "      test ! -f \"$root/abort\" || exit 96"
    , "      n=$((n+1)); [ $n -lt 1500 ] || exit 97; sleep .02"
    , "    done"
    , "  }"
    , "  echo \"$name entered\" >> \"$root/order\""
    , "  if test \"$name\" = b; then wait_for a1.pulled; fi"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
    , "  : > \"$root/$name.pulled\""
    , "  if test \"$name\" = a1; then"
    , "    wait_for release"
    , "    echo 'fatal: stopped after updating' >&2"
    , "    echo 'a1 signalling' >> \"$root/order\""
    , "    kill -KILL \"$$\""
    , "  fi"
    , "  exit 0"
    , "fi" ]
  let settle = do
        writeFile (root </> "abort") ""
        forM_ ["a1", "a2", "b"] $ \name -> do
          let record = root </> name ++ ".pid"
          known <- doesFileExist record
          when known $ do
            pid <- read . C.unpack <$> B.readFile record
            waitGone [pid]
  flip finally settle $ withProductOn box [] (scanRoot box) options $ \terminal -> during root terminal $ do
    menu terminal
    send terminal "a" >> waitFor terminal "(P)ull" >> waitKeyRead terminal
    send terminal "p"
    marker terminal (root </> "b.pulled")
    liveRows terminal "ok"
    echoing terminal >>= (@?= False)
    mapM headOf targets >>= (@?= [shared, old, independent])
    release
    menu terminal
    settled terminal ["a1 | Pull | err", "stopped after updating"]
    rowOf terminal "a1" >>= (@?= ["a1", "main", "ok", "err"])
    rowOf terminal "a2" >>= (@?= ["a2", "second", "ok"])
    rowOf terminal "b" >>= (@?= ["b", "main", "ok"])
    readDetails terminal ["Terminated by signal 9", "stopped after updating"]
    mapM headOf targets >>= (@?= [shared, shared, independent])
    mapM (\path -> B.readFile (path </> "a")) targets >>= (@?= ["shared update\n", "shared update\n", "independent update\n"])
    order <- C.lines <$> B.readFile (root </> "order")
    sort (take 2 order) @?= ["a1 entered", "b entered"]
    drop 2 order @?= ["a1 signalling", "a2 entered"]
    calls <- recordedCalls box
    sort [path | Call path ["pull"] <- calls] @?= sort targets
    sort <$> refreshes box >>= (@?= sort targets)

-- A genuine commit holds index.lock. Its hook exits on TERM but has a
-- writer that will run on release if the group was abandoned too early.
hook :: [String]
hook =
  [ "name=${PWD##*/}; root=$RC_INTERRUPT"
  , "test -d \"$root\" || exit 93"
  , "trap 'exit 1' TERM INT"
  , "("
  , "  trap '' TERM INT HUP"
  , "  : > \"$root/$name.ready\""
  , "  n=0; while [ ! -f \"$root/release\" ]; do"
  , "    test ! -f \"$root/abort\" || exit 96"
  , "    n=$((n+1)); [ $n -lt 1500 ] || exit 97; sleep .02"
  , "  done"
  , "  : > \"$root/$name.effect\""
  , ") &"
  , "child=$!"
  , "printf '%s %s %s\\n' \"$PPID\" \"$$\" \"$child\" > \"$root/$name.tmp\""
  , "mv \"$root/$name.tmp\" \"$root/$name.pids\""
  , "wait \"$child\" || exit 1" ]

-- Only check for existence. The test driver does not own these process IDs.
alive :: ProcessID -> IO Bool
alive pid = do
  result <- try (signalProcess nullSignal pid) :: IO (Either IOException ())
  case result of
    Right () -> return True
    Left err | isDoesNotExistError err -> return False
             | otherwise -> throwIO err

participants :: FilePath -> String -> IO [ProcessID]
participants root name = do
  ids <- map read . words . C.unpack <$> B.readFile (root </> name ++ ".pids")
  length ids @?= 3
  return ids

waitGone :: [ProcessID] -> Assertion
waitGone ids = eventually "the registered participants to retire" $ do
  present <- or <$> mapM alive ids
  return (if present then Nothing else Just ())

batchFailure :: Sandbox -> Assertion
batchFailure box = do
  (first, second, other) <- three box
  let root = sandboxRoot box
      attempt = root </> "interrupt"
      recovery = root </> "recover"
      targets = [repoPath first, second, repoPath other]
      names = ["a1", "a2", "b"]
      running = ["a1", "b"]
      environment dir = ("RC_INTERRUPT", dir) : productEnvironment box
      git path = fixtureGit box path
      origin repo branch = git (repoRemote repo) ["rev-parse", branch]
      remotes = sequence [origin first "main", origin first "second", origin other "main"]
      heads = mapM (\path -> git path ["rev-parse", "HEAD"]) targets
      effects dir = mapM (\name -> doesFileExist (dir </> name ++ ".effect")) names
      revisions = mapM (\path -> git path ["ls-files", "-s"]) targets
      lock path = doesFileExist (path </> ".git" </> "index.lock")
      release dir = writeFile (dir </> "release") ""
      settle dir = do
        writeFile (dir </> "abort") ""
        forM_ names $ \name -> do
          known <- doesFileExist (dir </> name ++ ".pids")
          when known (participants dir name >>= waitGone)
  mapM_ createDirectory [attempt, recovery]
  _ <- git second ["push", "-q", "-u", "origin", "refs/heads/second:refs/heads/second"]
  forM_ (zip targets names) $ \(path, name) -> write path "a" (C.pack (name ++ " changed\n"))
  forM_ [first, other] $ \repo -> writeHook (repoPath repo </> ".git") "pre-commit" hook
  before <- heads
  remotes >>= (@?= before)
  indexes <- revisions
  executable <- productExecutable
  requireSafeRepositories box (environment attempt) (scanRoot box)
  -- Keep the terminal alive after the interrupt, just as a shell would.
  -- The exact mode and a subsequent real read both have to survive.
  let shell = unlines
        [ "before=$(stty -g) || exit 90"
        , "trap : INT"
        , "\"$@\""
        , "code=$?"
        , "test ! -f \"$RC_INTERRUPT/abort\" || exit 96"
        , "echo \"back in shell $code\""
        , "IFS= read -r line && test \"$line\" = restored || exit 93"
        , "after=$(stty -g) || exit 91"
        , "test \"$before\" = \"$after\" || exit 92" ]
      command = ["-c", shell, "sh", executable, "--path", scanRoot box] ++ options
  flip finally (settle attempt) $ onTerminal (environment attempt) root "/bin/sh" command $ \terminal -> during attempt terminal $ do
    menu terminal
    _ <- ask terminal "interrupted"
    send terminal "y"
    held <- fmap concat $ forM running $ \name -> do
      mapM_ (marker terminal . (attempt </>)) [name ++ ".ready", name ++ ".pids"]
      participants attempt name
    mapM_ (\pid -> alive pid >>= assertBool "the interrupted participant is already gone") held
    liveRows terminal "run"
    mapM lock [repoPath first, repoPath other] >>= (@?= [True, True])
    echoing terminal >>= (@?= False)
    send terminal "qacbusy-input\ry\r"
    interrupt terminal
    waitFor terminal "back in shell 130"
    waitLineRead terminal
    echoing terminal >>= (@?= True)
    text <- transcript terminal
    assertBool "echoed input while busy" (not ("busy-input" `B.isInfixOf` text))
    release attempt
    waitGone held
    effects attempt >>= (@?= [False, False, False])
    send terminal "restored\r"
    waitExit terminal >>= (@?= ExitSuccess)
  calls <- recordedCalls box
  sort [p | Call p ("commit":_) <- calls] @?= sort [repoPath first, repoPath other]
  [p | Call p ("push":_) <- calls] @?= []
  refreshes box >>= (@?= [])
  mapM lock [repoPath first, repoPath other] >>= (@?= [False, False])
  heads >>= (@?= before)
  remotes >>= (@?= before)
  revisions >>= (@?= indexes)
  -- Run the same hooks again and let their writers actually finish.
  -- No earlier key can confirm this new preview.
  forgetCalls box
  flip finally (settle recovery) $ withProductOn box [("RC_INTERRUPT", recovery)] (scanRoot box) options $ \terminal -> during recovery terminal $ do
    menu terminal
    preview <- ask terminal "after interruption"
    assertBool (show preview) (any ("y = yes" `B.isInfixOf`) preview)
    heads >>= (@?= before)
    effects recovery >>= (@?= [False, False, False])
    release recovery
    void (confirmed terminal)
    effects recovery >>= (@?= [True, True, True])
    updated <- heads
    assertBool "all three worktrees committed" (and (zipWith (/=) before updated))
    remotes >>= (@?= updated)
    forM_ targets $ \path -> git path ["status", "--porcelain"] >>= (@?= "")
    sort <$> refreshes box >>= (@?= sort targets)
