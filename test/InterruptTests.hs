{-# LANGUAGE OverloadedStrings #-}

-- | An action that ends by signal and an interrupted dashboard are
-- different events. Observe each with a waiting worktree in the batch.
module InterruptTests (interruptTests) where

import Control.Exception (IOException, finally, onException, throwIO, try)
import Control.Monad (forM, forM_, void, when)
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
  ]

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
      matches (name, state) = any (\row -> take 1 row == [name] && take 1 (reverse row) == [state]) rows
  return (if all matches [("a1", "run"), ("a2", "wait"), ("b", other)] then Just () else Nothing)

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
