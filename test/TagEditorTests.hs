{-# LANGUAGE OverloadedStrings #-}

-- | Real dashboards, each on its own terminal. A waiting message is proof of
-- a failed nonblocking lock attempt, not just of reaching the tag menu.
module TagEditorTests (tagEditorTests) where

import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate, sort)
import Dashboard (TagEdit(..))
import GHC.Clock (getMonotonicTime)
import Sandbox (Sandbox(..), cloneOf, home, newRepo, productEnvironment, recordedCalls, repoPath,
                requireInside, requireSafeRepositories, scanRoot, withSandbox)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameDirectory)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Posix.Files (createSymbolicLink, readSymbolicLink, removeLink)
import System.Posix.IO (closeFd)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Types (ProcessID)
import Taggy (edit, scan)
import Tags.Format (Record(..), decodeStore, records)
import Tags.Native (fingerprint, openDirectory, tryLock, unlock)
import Tags.Store (Result(..), Stage(..))
import Terminal (Terminal, ownedProgram, screen, send, transcript, waitExit, waitFor, waitKeyRead)
import TerminalTests (numberedRows, clearFilters, filterBy, menu, promptBy, settled, withProductOn)
import Test.Tasty
import Test.Tasty.HUnit

data Fixture = Fixture { box :: Sandbox, alpha :: FilePath, beta :: FilePath, other :: FilePath }

tagFile :: FilePath -> FilePath
tagFile directory = directory </> ".config" </> "repoconductor" </> "tags.shi"

live :: Fixture -> FilePath
live = tagFile . home . box

fixture :: Bool -> (Fixture -> IO String) -> IO String
fixture seed action = withSandbox $ \sandbox -> do
  [a,b,c] <- mapM (fmap repoPath . newRepo sandbox) ["alpha","beta","other"]
  let f = Fixture sandbox a b c
      add paths name = do
        roots <- scan paths
        edit (const (return ())) (live f) roots paths (AddTag name) >>= (@?= Saved [])
  requireInside sandbox "direct store" (live f)
  createDirectoryIfMissing True (takeDirectory (live f))
  when seed $ add [a,b] "old" >> add [c] "keep"
  report <- action f
  recordedCalls sandbox >>= (@?= [])
  bytes <- B.readFile (live f)
  return (report ++ ", final store " ++ show (B.length bytes) ++ " bytes")

-- A separate configuration directory points at the first user's actual
-- file. Only children receive these environments. The test runner keeps its own.
linkedHome :: Fixture -> IO FilePath
linkedHome f = do
  let root = sandboxRoot (box f) </> "second"
  requireInside (box f) "second home" root
  createDirectoryIfMissing True (takeDirectory (tagFile root))
  createSymbolicLink (live f) (tagFile root)
  requireInside (box f) "linked store" (tagFile root)
  return root

dashboard :: Fixture -> FilePath -> FilePath -> (Terminal -> IO a) -> IO a
dashboard f directory root action = do
  let variables = [("HOME",directory), ("XDG_CONFIG_HOME",directory </> ".config")]
  mapM_ (requireInside (box f) "editor configuration") [directory, takeDirectory (tagFile directory), tagFile directory]
  withProductOn (box f) variables root ["--no-startup-refresh"] $ \terminal -> menu terminal >> action terminal

quit :: Terminal -> Assertion
quit terminal = send terminal "q" >> waitExit terminal >>= (@?= ExitSuccess)

owned :: Terminal -> IO ProcessID
owned terminal = ownedProgram terminal >>= maybe (assertFailure "editor already reaped") return

terminateEditor :: Terminal -> Assertion
terminateEditor terminal = do
  owned terminal >>= signalProcess sigKILL
  waitExit terminal >>= (@?= ExitFailure (negate (fromIntegral sigKILL)))
  ownedProgram terminal >>= (@?= Nothing)

type Rows = [(FilePath,[String])]

row :: FilePath -> [String] -> [B.ByteString]
row path labels = [C.pack (takeFileName path), "not", "read", "?", "?", "?"]
               ++ [C.pack (intercalate "|" labels) | not (null labels)]

table :: Terminal -> IO [[B.ByteString]]
table terminal = map (drop 1) <$> (screen terminal >>= numberedRows)

checkTable :: Terminal -> Rows -> Assertion
checkTable terminal expected = table terminal >>= (@?= map (uncurry row) expected)

bound :: Rows -> IO [Record]
bound = mapM (\(path, labels) -> Bound path <$> fingerprint path <*> pure labels)

checkDisk :: Fixture -> [Record] -> Assertion
checkDisk f expected = do
  bytes <- B.readFile (live f)
  store <- either assertFailure return (decodeStore bytes)
  sort (records store) @?= sort expected

-- Check the whole file, a fresh view and the actual positive and negative
-- selections. In this fixture each search term matches only the exact label.
restart :: Fixture -> Rows -> Assertion
restart f expected = do
  checkDisk f =<< bound expected
  dashboard f (home (box f)) (scanRoot (box f)) $ \terminal -> do
    let rows = expected ++ [(path,[]) | path <- [beta f,other f], path `notElem` map fst expected]
    checkTable terminal rows
    forM_ [("red", elem "red"), ("blue", elem "blue"), ("!red", notElem "red")] $ \(query,accept) -> do
      filterBy terminal "t" query
      checkTable terminal (filter (accept . snd) rows)
      clearFilters terminal
    quit terminal

-- Stop at the last input, before dispatch. A success is observed on the
-- settled dashboard, not in the echo of that input.
prepare :: Terminal -> TagEdit -> IO B.ByteString
prepare terminal change = case change of
  AddTag name -> line "a" name
  RemoveTag name -> line "r" name
  ClearTags -> do
    send terminal "t" >> waitFor terminal "(C)lear" >> waitKeyRead terminal
    return "c"
  where
    line key name = do
      promptBy terminal [("t","(A)dd"), (key,"Tag:")]
      return (C.pack name <> "\r")

waiting :: B.ByteString
waiting = "Waiting for another tag editor..."

success :: Terminal -> Assertion
success terminal = menu terminal >> noWarning terminal

noWarning :: Terminal -> Assertion
noWarning terminal = do
  frame <- screen terminal
  assertBool (C.unpack frame) (not (any (`B.isInfixOf` frame) ["Tags not saved", "Tags unavailable", "Check cleanup"]))

hold :: Fixture -> IO a -> IO a
hold f action = bracket (openDirectory (takeDirectory (live f))) closeFd $ \fd ->
  bracket_ (tryLock fd >>= (@?= True)) (unlock fd) action

data Pair = Creation | Together | Disjoint | Spaced | Killed deriving Eq

-- Both editors have already displayed their old view before either input
-- is sent. For competing additions either serial order is legal. The two
-- resulting screens and the final bytes must agree on which one happened.
pair :: Pair -> Fixture -> IO String
pair kind f = do
  let direct = home (box f)
      a = alpha f
      b = if kind == Disjoint then beta f else a
      initial = ["old" | kind /= Creation]
      red = initial ++ ["red"]
      blue = initial ++ ["blue"]
      snapshot = if kind == Creation then doesFileExist (live f) >>= (@?= False)
                 else checkDisk f =<< bound [(a,initial),(beta f,initial),(other f,["keep"])]
  secondHome <- if kind == Creation then return direct else linkedHome f
  (result,elapsed) <- dashboard f direct a $ \one -> dashboard f secondHome b $ \two -> do
    firstPid <- owned one
    secondPid <- owned two
    assertBool "expected distinct editor processes" (firstPid /= secondPid)
    checkTable one [(a,initial)]
    checkTable two [(b,initial)]
    first <- prepare one (AddTag "red")
    second <- prepare two (AddTag "blue")
    start <- getMonotonicTime
    (ready,released) <-
      if kind == Spaced then do
        send one first >> success one
        checkTable one [(a,red)]
        checkDisk f =<< bound [(a,red),(beta f,initial),(other f,["keep"])]
        split <- getMonotonicTime
        send two second
        return (split,split)
      else hold f $ do
        send one first
        send two second
        waitFor one waiting
        waitFor two waiting
        both <- getMonotonicTime
        snapshot
        when (kind == Killed) (terminateEditor one >> snapshot)
        leave <- getMonotonicTime
        return (both,leave)
    unless (kind `elem` [Spaced,Killed]) (success one)
    success two
    end <- getMonotonicTime
    when (kind == Spaced) $ forM_ [one,two] $ \terminal -> do
      text <- transcript terminal
      assertBool "spaced edit unexpectedly waited" (not (waiting `B.isInfixOf` text))
    right <- table two
    final <- if kind == Killed then checkTable two [(a,blue)] >> return blue else do
      left <- table one
      let forward = (left,right) == ([row a red],[row b (red ++ ["blue"])])
          backward = (left,right) == ([row a (blue ++ ["red"])],[row b blue])
      case kind of
        Disjoint -> checkTable one [(a,red)] >> checkTable two [(b,blue)] >> return red
        _ | forward -> return (red ++ ["blue"])
          | backward && kind /= Spaced -> return (blue ++ ["red"])
          | otherwise -> assertFailure ("no serial order for " ++ show (left,right))
    unless (kind == Killed) (quit one)
    if kind == Killed then terminateEditor two else quit two
    return (final, "first input to " ++ (if kind == Spaced then "first save " else "both waiting ")
      ++ show (ready - start) ++ " s, remaining edit time " ++ show (end - released) ++ " s, total " ++ show (end - start) ++ " s")
  unless (kind == Creation) $ readSymbolicLink (tagFile secondHome) >>= (@?= live f)
  restart f $ (a,result) : if kind == Creation then [] else [(beta f, if kind == Disjoint then blue else initial),(other f,["keep"])]
  return elapsed

-- Use the suite's production transaction as the first writer. The product
-- must contend while the candidate is still private. This orders the edits
-- without assuming which of two polling processes the kernel will schedule.
ahead :: Fixture -> Terminal -> TagEdit -> TagEdit -> Assertion -> IO String
ahead f terminal first second during = do
  keys <- prepare terminal second
  roots <- scan [alpha f]
  old <- B.readFile (live f)
  seen <- newIORef Nothing
  let observe Staged = do
        readIORef seen >>= (@?= Nothing)
        start <- getMonotonicTime
        send terminal keys >> waitFor terminal waiting
        reached <- getMonotonicTime
        B.readFile (live f) >>= (@?= old)
        during
        writeIORef seen (Just (start,reached))
      observe _ = return ()
  edit observe (live f) roots [alpha f] first >>= (@?= Saved [])
  (start,reached) <- readIORef seen >>= maybe (assertFailure "missing staged edit") return
  menu terminal
  end <- getMonotonicTime
  return ("waiting after " ++ show (reached - start) ++ " s, settled in " ++ show (end - start) ++ " s")

ordered :: String -> TagEdit -> TagEdit -> [String] -> TestTree
ordered title first second expected = testCaseInfo title $ fixture True $ \f -> do
  alternate <- linkedHome f
  elapsed <- dashboard f alternate (alpha f) $ \terminal -> do
    checkTable terminal [(alpha f,["old"])]
    timing <- ahead f terminal first second (return ())
    noWarning terminal
    checkTable terminal [(alpha f,expected)]
    quit terminal
    return timing
  readSymbolicLink (tagFile alternate) >>= (@?= live f)
  restart f [(alpha f,expected),(beta f,["old"]),(other f,["keep"])]
  return elapsed

tagEditorTests :: TestTree
tagEditorTests = testGroup "tag editors"
  [ testCaseInfo "two first edits create one complete store" $ fixture False (pair Creation)
  , testCaseInfo "two additions through direct and linked stores" $ fixture True (pair Together)
  , testCaseInfo "different scans retain both edits and outside labels" $ fixture True (pair Disjoint)
  , testCaseInfo "spaced edits with stale dashboards" $ fixture True (pair Spaced)
  , testCaseInfo "kill one blocked editor and its peer after saving" $ fixture True (pair Killed)
  , ordered "remove then add back from a stale editor" (RemoveTag "old") (AddTag "old") ["old"]
  , ordered "remove a preceding addition" (AddTag "red") (RemoveTag "red") ["old"]
  , ordered "clear then add from a stale editor" ClearTags (AddTag "red") ["red"]
  , ordered "clear including a preceding addition" (AddTag "red") ClearTags []
  , testCaseInfo "one changed target during contention refuses the whole selection" $ fixture True $ \f -> do
      let sandbox = box f
          original = sandboxRoot sandbox </> "original"
          rows = [(alpha f,["old","red"]),(beta f,["old"]),(other f,["keep"])]
      replacement <- cloneOf sandbox (beta f) (sandboxRoot sandbox </> "replacement")
      mapM_ (requireInside sandbox "replacement fixture") [original,replacement]
      requireSafeRepositories sandbox (productEnvironment sandbox) replacement
      expected <- bound rows
      elapsed <- dashboard f (home sandbox) (scanRoot sandbox) $ \terminal -> do
        filterBy terminal "t" "old"
        checkTable terminal [(alpha f,["old"]),(beta f,["old"])]
        timing <- ahead f terminal (AddTag "red") (AddTag "blue") $ do
          renameDirectory (beta f) original
          renameDirectory replacement (beta f)
        settled terminal ["Tags not saved.", "directory changed"]
        checkDisk f expected
        quit terminal
        return timing
      renameDirectory (beta f) replacement
      renameDirectory original (beta f)
      restart f rows
      return elapsed
  , testCaseInfo "settings redirected during real lock contention protect the file" $ fixture False $ \f -> do
      let tags = live f
          config = takeDirectory tags </> "config.toml"
      B.writeFile tags ""
      dashboard f (home (box f)) (alpha f) $ \terminal -> do
        keys <- prepare terminal (AddTag "red")
        hold f $ do
          send terminal keys >> waitFor terminal waiting
          createSymbolicLink tags config
        menu terminal
        settled terminal ["Tags not saved.", "config.toml"]
        readSymbolicLink config >>= (@?= tags)
        B.readFile tags >>= (@?= "")
        removeLink config
        prepare terminal (AddTag "red") >>= send terminal
        success terminal
        checkTable terminal [(alpha f,["red"])]
        quit terminal
      restart f [(alpha f,["red"])]
      return "released after a failed lock attempt"
  , testCaseInfo "a real timeout preserves the file and a retry succeeds" $ fixture True $ \f -> do
      elapsed <- dashboard f (home (box f)) (alpha f) $ \terminal -> do
        checkTable terminal [(alpha f,["old"])]
        before <- B.readFile (live f)
        keys <- prepare terminal (AddTag "red")
        duration <- hold f $ do
          start <- getMonotonicTime
          send terminal keys >> waitFor terminal waiting >> menu terminal
          end <- getMonotonicTime
          settled terminal ["Tags not saved.", "lock"]
          B.readFile (live f) >>= (@?= before)
          return (end - start)
        assertBool (show duration ++ " s") (duration >= 2.9 && duration < 12)
        prepare terminal (AddTag "red") >>= send terminal
        success terminal
        checkTable terminal [(alpha f,["old","red"])]
        quit terminal
        return duration
      restart f [(alpha f,["old","red"]),(beta f,["old"]),(other f,["keep"])]
      return ("wait and timeout in " ++ show elapsed ++ " s")
  ]
