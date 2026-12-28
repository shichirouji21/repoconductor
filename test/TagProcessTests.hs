{-# LANGUAGE OverloadedStrings #-}

-- | Independent editors using the same operations as the dashboard. The test
-- runner, not the product, can stop one at a particular transaction boundary.
module TagProcessTests (tagProcessTests, tagWorker) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (bracket, try)
import Control.Monad (forM_, unless, when)
import Dashboard (TagEdit(..))
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (isInfixOf, isPrefixOf, sort)
import GHC.Clock (getMonotonicTime)
import Sandbox (Sandbox(..), eventually, exitCode, holds, home, productEnvironment, requireInside, scanRoot, withSandbox)
import System.Directory (createDirectory, doesFileExist, listDirectory, renameDirectory, renameFile)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus, readSymbolicLink, rename, setFileMode)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (sigKILL, signalProcess, installHandler, sigXFSZ, Handler(Ignore))
import System.Posix.Resource
import System.Posix.Temp (mkdtemp)
import System.Posix.Types (FileMode, ProcessID)
import System.Process (CreateProcess(..), ProcessHandle, StdStream(NoStream), createProcess, getPid, proc)
import System.Timeout (timeout)
import Taggy (edit, scan, review, adopt)
import Publish.Text (pathBytes, pathString)
import Tags.Format (Record(..), decodeStore, records)
import Tags.Store (Result(..), Stage(..), readStore)
import Test.Tasty
import Test.Tasty.HUnit

-- One new directory per child. A marker names the participating process and
-- only becomes visible once complete. Giving up is never a successful release.
tagWorker :: [String] -> IO ()
tagWorker [_, "silent"] = return ()  -- control: successful exit, no observation
tagWorker (directory : pause : file : operation : name : paths@(_:_)) = do
  pid <- getProcessID
  let mark key = do
        let path = directory </> key
        writeFile (path ++ ".part") (show pid)
        renameFile (path ++ ".part") path
      observe (Partial path) = record (Partial (takeFileName path))
      observe stage = when (stage `elem` [Waiting, Locked, ReadInput, BackupReady, Staged, Published]) (record stage)
      record stage = do
        mark (show stage)
        when (show stage == pause) $ do
          let released = doesFileExist (directory </> "go") >>= \go -> unless go (threadDelay 1000 >> released)
          answer <- timeout 20000000 released
          case answer of
            Nothing -> mark "expired" >> ioError (userError "tag worker hold expired")
            Just () -> mark "released"
  change <- case operation of
    "add" -> return (AddTag name)
    "remove" -> return (RemoveTag name)
    "clear" -> return ClearTags
    _ -> ioError (userError "unknown tag operation")
  frozen <- scan paths
  mark "scanned"
  -- Only this worker receives the limit. The prefix is written before the
  -- kernel refuses the rest, with enough room left for the result marker.
  when (pause == "size-limit") $ do
    _ <- installHandler sigXFSZ Ignore Nothing
    limits <- getResourceLimit ResourceFileSize
    setResourceLimit ResourceFileSize limits { softLimit = ResourceLimit 4096 }
    limited <- getResourceLimit ResourceFileSize
    unless (softLimit limited == ResourceLimit 4096) (fail "missing write limit")
    mark "limited"
  result <- if pause == "review"
    then case paths of
      [one] -> do
        approval <- review file frozen one >>= either fail return
        adopt observe file frozen approval
      _ -> fail "expected one destination"
    else edit observe file frozen paths change
  writeFile (directory </> "result") (show result)
tagWorker _ = ioError (userError "invalid tag worker arguments")

data Child = Child FilePath ProcessHandle ProcessID

-- Just this thread waits for or signals the child. Even when a test fails
-- inside a hold the child is killed and reaped before removing its sandbox.
launch :: Sandbox -> FilePath -> [String] -> (Child -> IO a) -> IO a
launch = launchWith []

launchWith :: [(String,String)] -> Sandbox -> FilePath -> [String] -> (Child -> IO a) -> IO a
launchWith settings sandbox executable arguments action = do
  directory <- mkdtemp (holds sandbox </> "editor-")
  mapM_ (requireInside sandbox "worker path") [directory, home sandbox, sandboxRoot sandbox]
  let start = do
        (_, _, _, handle) <- createProcess (proc executable ("--tag-worker" : directory : arguments ++ ["+RTS", "-N1", "-RTS"]))
          { cwd = Just (sandboxRoot sandbox), env = Just (settings ++ filter ((`notElem` map fst settings) . fst) (productEnvironment sandbox)), std_in = NoStream, close_fds = True }
        return handle
      stop handle = do
        getPid handle >>= mapM_ (signalProcess sigKILL)
        _ <- eventually "tag worker to exit" (exitCode handle)
        return ()
  bracket start stop $ \handle -> do
    pid <- maybe (assertFailure "worker missing after launch") return =<< getPid handle
    action (Child directory handle pid)

observed :: Child -> String -> Assertion
observed (Child directory handle pid) key = eventually ("tag worker " ++ show pid ++ " at " ++ key) $ do
  ended <- exitCode handle
  let path = directory </> key
  present <- doesFileExist path
  if present then do
    B.readFile path >>= (@?= C.pack (show pid))
    return (Just ())
  else case ended of
    Nothing -> return Nothing
    Just code -> assertFailure ("missing " ++ key ++ " after " ++ show code ++ " from " ++ show pid)

editor :: Sandbox -> FilePath -> [FilePath] -> TagEdit -> Maybe Stage -> (Child -> IO a) -> IO a
editor sandbox file paths change hold action = do
  mapM_ (requireInside sandbox "tag edit") (file : takeDirectory file : paths)
  let parameters = case change of
        AddTag name -> ["add", name]
        RemoveTag name -> ["remove", name]
        ClearTags -> ["clear", ""]
  self <- getExecutablePath
  launch sandbox self (maybe "-" show hold : file : parameters ++ paths) $ \child -> do
    observed child "scanned"
    forM_ hold $ \stage -> observed child (show stage) >> stillHeld child
    action child

stillHeld :: Child -> Assertion
stillHeld (Child directory handle _) = do
  exitCode handle >>= (@?= Nothing)
  forM_ ["expired", "released", "result"] $ \key -> doesFileExist (directory </> key) >>= (@?= False)

contending :: Child -> Child -> Assertion
contending owner contender@(Child directory _ _) = do
  observed contender (show Waiting)
  stillHeld owner
  stillHeld contender
  forM_ [Locked, ReadInput, Staged, Published] $ \stage -> doesFileExist (directory </> show stage) >>= (@?= False)

release :: Child -> Assertion
release child@(Child directory _ _) = do
  stillHeld child
  writeFile (directory </> "go") ""
  observed child "released"

killHeld :: Child -> Assertion
killHeld child@(Child _ handle pid) = do
  stillHeld child
  signalProcess sigKILL pid
  eventually "the killed editor to exit" (exitCode handle) >>= (@?= ExitFailure (negate (fromIntegral sigKILL)))

finish :: Child -> IO String
finish (Child directory handle _) = do
  eventually "the editor to settle" (exitCode handle) >>= (@?= ExitSuccess)
  doesFileExist (directory </> "expired") >>= (@?= False)
  C.unpack <$> B.readFile (directory </> "result")

saved :: Child -> Assertion
saved child = do
  finish child >>= (@?= show (Saved []))
  mapM_ (observed child . show) [Locked, ReadInput, Staged, Published]

refused :: Child -> IO String
refused child@(Child directory _ _) = do
  answer <- finish child
  assertBool answer ("NotSaved " `isPrefixOf` answer && answer /= show (NotSaved ""))
  doesFileExist (directory </> show Published) >>= (@?= False)
  return answer

-- Targets here are directories. Git and the terminal are exercised separately.
fixture :: (Sandbox -> FilePath -> FilePath -> FilePath -> FilePath -> IO a) -> IO a
fixture use = withSandbox $ \sandbox -> do
  let file = home sandbox </> "tags.shi"
      a = scanRoot sandbox </> "a"
      b = scanRoot sandbox </> "b"
      outside = scanRoot sandbox </> "outside"
  mapM_ createDirectory [a, b, outside]
  use sandbox file a b outside

linked :: Sandbox -> FilePath -> IO FilePath
linked sandbox file = do
  let alias = sandboxRoot sandbox </> "tags.shi"
  createSymbolicLink file alias
  requireInside sandbox "linked tag file" alias
  return alias

add :: FilePath -> [FilePath] -> String -> Assertion
add file paths name = do
  frozen <- scan paths
  edit (const (return ())) file frozen paths (AddTag name) >>= (@?= Saved [])

assertLabels :: FilePath -> [(FilePath, [String])] -> Assertion
assertLabels file expected = do
  bytes <- B.readFile file
  store <- either assertFailure return (decodeStore bytes)
  let labels (Bound path _ names) = (path, names)
      labels (Pending _ path names) = (path, names)
  sort (map labels (records store)) @?= sort expected
  sort [path | Pending _ path _ <- records store] @?= sort [path | (path, _) <- expected, not (isAbsolute path)]

mode :: FilePath -> FileMode -> Assertion
mode path expected = do
  status <- getFileStatus path
  fileMode status .&. 0o7777 @?= expected

beside :: FilePath -> String -> IO [FilePath]
beside file prefix = do
  let parent = takeDirectory file
  names <- listDirectory parent
  return [parent </> name | name <- names, prefix `isPrefixOf` name]

candidate :: FilePath -> IO FilePath
candidate file = do
  helpers <- beside file ".tags-"
  case helpers of
    [directory] -> mode directory 0o700 >> return (directory </> "candidate")
    _ -> assertFailure ("expected one staging directory: " ++ show helpers)

-- The second editor reaches the lock while the first one's new bytes are
-- still unpublished. Reading before locking can miss the first change, even
-- if each replacement is itself atomic.
ordered :: String -> Bool -> TagEdit -> TagEdit -> [String] -> TestTree
ordered title disjoint first second expected = testCase title $ fixture $ \sandbox file a b outside -> do
  add file [a, outside] "old"
  add file [a] "stay"
  alias <- linked sandbox file
  before <- B.readFile file
  editor sandbox alias [a] first (Just Staged) $ \owner ->
    editor sandbox file [if disjoint then b else a] second Nothing $ \contender -> do
      contending owner contender
      B.readFile file >>= (@?= before)
      release owner
      saved owner
      saved contender
  readSymbolicLink alias >>= (@?= file)
  assertLabels alias $ [(outside, ["old"]), (a, expected)] ++ [(b, ["second"]) | disjoint]

death :: Stage -> TestTree
death stage = testCaseInfo ("kill at " ++ show stage ++ " and hand off to a linked writer") $
  fixture $ \sandbox file a _ outside -> do
    add file [a, outside] "old"
    setFileMode file 0o640
    alias <- linked sandbox file
    old <- B.readFile file
    let first = [(a, ["old", "first"]), (outside, ["old"])]
    editor sandbox file [a] (AddTag "first") (Just stage) $ \owner -> do
      if stage == Staged then do
        pending <- candidate file
        mode pending 0o640
        assertLabels pending first
        B.readFile file >>= (@?= old)
      else assertLabels file first
      atDeath <- B.readFile file
      editor sandbox alias [a] (AddTag "next") (Just Waiting) $ \contender -> do
        contending owner contender
        start <- getMonotonicTime
        killHeld owner
        B.readFile file >>= (@?= atDeath)
        mode file 0o640
        release contender
        saved contender
        end <- getMonotonicTime
        readSymbolicLink alias >>= (@?= file)
        mode file 0o640
        assertLabels alias [(a, ["old"] ++ ["first" | stage == Published] ++ ["next"]), (outside, ["old"])]
        return ("kill, reap and save in " ++ show (end - start) ++ " s")

tagProcessTests :: TestTree
tagProcessTests = testGroup "tag processes"
  [ testCase "failed launch and a successful child without a marker are both detected" $ withSandbox $ \sandbox -> do
      bad <- tryIOError (launch sandbox (sandboxRoot sandbox </> "absent") [] (const (return ())))
      case bad of
        Left reason | isDoesNotExistError reason -> return ()
        _ -> assertFailure ("unexpected launch result " ++ show bad)
      self <- getExecutablePath
      launch sandbox self ["silent"] $ \child -> do
        result <- try (observed child "scanned")
        case result of
          Left (HUnitFailure _ why) | "missing scanned after ExitSuccess" `isInfixOf` why -> return ()
          _ -> assertFailure ("missing observation was not detected: " ++ show result)
        missing <- tryIOError (finish child)
        case missing of
          Left reason | isDoesNotExistError reason -> return ()
          _ -> assertFailure ("missing result was not detected: " ++ show missing)
  , testCase "old escaped bytes and Unicode paths meet across ASCII and UTF-8 edits" $
      fixture $ \sandbox file _ _ _ -> do
        self <- getExecutablePath
        let dir = scanRoot sandbox </> "x-æ"
            viaBytes = pathString (pathBytes dir)
            escaped = scanRoot sandbox </> "x-\xdcc3\xdca6"
            values = ["one","æ",""] :: [String]
            old = C.pack (unlines [show (p,values) | p <- [escaped,viaBytes]])
            start encoding language pause label = do
              let settings = [("REPOCONDUCTOR_SUITE_ENCODING",encoding),("LC_ALL",language)]
              launchWith settings sandbox self [pause,file,"add",label,dir] saved
        createDirectory dir
        mapM_ (requireInside sandbox "locale test") [dir,file,takeDirectory file]
        B.writeFile file old
        start "ASCII" "C" "review" ""
        assertLabels file [(dir,values)]
        start "UTF-8" "en_US.UTF-8" "-" "utf"
        start "ASCII" "C" "-" "ascii"
        assertLabels file [(dir,values ++ ["utf","ascii"])]
  , testCase "a real file-size limit cuts a staged write and preserves the live file" $
      fixture $ \sandbox file a _ _ -> do
        add file [a] "old"
        before <- B.readFile file
        self <- getExecutablePath
        mapM_ (requireInside sandbox "file size test") [a,file,takeDirectory file]
        launch sandbox self ["size-limit",file,"add",replicate 6000 'a',a] $ \worker -> do
          observed worker "limited"
          observed worker (show (Partial "candidate"))
          why <- refused worker
          assertBool why ("File too large" `isInfixOf` why || "file too large" `isInfixOf` why)
        B.readFile file >>= (@?= before)
        beside file ".tags-" >>= (@?= [])
        add file [a] "after"
        assertLabels file [(a,["old","after"])]
  , testCase "two creators agree on one new file" $ fixture $ \sandbox file a _ _ ->
      editor sandbox file [a] (AddTag "first") (Just Staged) $ \owner ->
        editor sandbox file [a] (AddTag "second") Nothing $ \contender -> do
          contending owner contender
          doesFileExist file >>= (@?= False)
          release owner
          saved owner
          saved contender
          assertLabels file [(a, ["first", "second"])]
          mode file 0o600
  , ordered "distinct adds to one directory" False (AddTag "first") (AddTag "second") ["old", "stay", "first", "second"]
  , ordered "disjoint edits in different scans" True (AddTag "first") (AddTag "second") ["old", "stay", "first"]
  , ordered "remove then add back at the end" False (RemoveTag "old") (AddTag "old") ["stay", "old"]
  , ordered "remove the preceding addition" False (AddTag "new") (RemoveTag "new") ["old", "stay"]
  , ordered "clear then add" False ClearTags (AddTag "old") ["old"]
  , ordered "add then clear" False (AddTag "new") ClearTags []
  , death Staged
  , death Published
  , testCase "death during backup leaves only private debris and permits a fresh conversion" $
      fixture $ \sandbox file a _ _ -> do
        let original = "unscanned/red/blue\n"
            backups = beside file "tags.shi.backup-"
        B.writeFile file original
        editor sandbox file [a] (AddTag "first") (Just (Partial "original")) $ \owner -> do
          staging <- takeDirectory <$> candidate file
          let partial = staging </> "original"
          mode partial 0o600
          fragment <- B.readFile partial
          assertBool "expected a partial backup" (not (B.null fragment) && fragment /= original && fragment `B.isPrefixOf` original)
          killHeld owner
          backups >>= (@?= [])
          B.readFile file >>= (@?= original)
          add file [a] "retry"
          found <- backups
          length found @?= 1
          mapM_ (\path -> B.readFile path >>= (@?= original)) found
          B.readFile partial >>= (@?= fragment)
          assertLabels file [(a, ["retry"]), ("unscanned", ["red", "blue"])]
  , testCase "death after backup keeps the original and the next conversion keeps both backups" $
      fixture $ \sandbox file a _ _ -> do
        let original = "unscanned/red/blue\n"
            backups = beside file "tags.shi.backup-"
            check path = mode path 0o600 >> B.readFile path >>= (@?= original)
        B.writeFile file original
        editor sandbox file [a] (AddTag "first") (Just BackupReady) $ \owner -> do
          found <- backups
          length found @?= 1
          mapM_ check found
          killHeld owner
          B.readFile file >>= (@?= original)
          add file [a] "retry"
          allCopies <- backups
          length allCopies @?= 2
          assertBool "the previous backup disappeared" (all (`elem` allCopies) found)
          mapM_ check allCopies
          assertLabels file [(a, ["retry"]), ("unscanned", ["red", "blue"])]
  , testCase "replacing one target during a wait rejects the batch and keeps the previous edit" $
      fixture $ \sandbox file a b outside -> do
        add file [a,b,outside] "old"
        editor sandbox file [a] (AddTag "first") (Just Staged) $ \owner ->
          editor sandbox file [a,b] (AddTag "both") Nothing $ \contender -> do
            contending owner contender
            next <- B.readFile =<< candidate file
            renameDirectory b (b ++ "-gone")
            createDirectory b
            release owner
            saved owner
            _ <- refused contender
            observed contender (show Locked)
            B.readFile file >>= (@?= next)
            assertLabels file [(a, ["old","first"]), (b, ["old"]), (outside, ["old"])]
  , testCase "a selected link changes after staging and before the last check" $
      fixture $ \sandbox file a b outside -> do
        let alias = scanRoot sandbox </> "link"
        createSymbolicLink b alias
        add file [a,b,outside] "old"
        old <- B.readFile file
        editor sandbox file [a,alias] (AddTag "both") (Just Staged) $ \owner -> do
          createSymbolicLink outside (alias ++ "-next")
          rename (alias ++ "-next") alias
          release owner
          _ <- refused owner
          B.readFile file >>= (@?= old)
  , testCaseInfo "contention expires while the owner still holds the lock" $
      fixture $ \sandbox file a _ _ -> do
        add file [a] "old"
        old <- B.readFile file
        editor sandbox file [a] (AddTag "first") (Just ReadInput) $ \owner -> do
          start <- getMonotonicTime
          answer <- editor sandbox file [a] (AddTag "second") Nothing $ \contender@(Child directory _ _) -> do
            contending owner contender
            refusal <- refused contender
            assertBool refusal ("lock" `isInfixOf` refusal)
            doesFileExist (directory </> show Locked) >>= (@?= False)
            return refusal
          end <- getMonotonicTime
          stillHeld owner
          B.readFile file >>= (@?= old)
          release owner
          saved owner
          assertLabels file [(a, ["old", "first"])]
          let elapsed = end - start
          assertBool (show elapsed ++ " s, " ++ answer) (elapsed >= 2.9 && elapsed < 12)
          return (show elapsed ++ " s including launch, " ++ answer)
  , testCaseInfo "a reader sees both complete versions and nothing else during replacement" $
      fixture $ \sandbox file a _ outside -> do
        -- More than one input buffer. Preserve every pending source too.
        let others = [("unscanned-" ++ show n, ["red","blue"]) | n <- [1..2000 :: Int]]
        C.writeFile file (C.unlines [C.pack (key ++ "/red/blue") | (key,_) <- others])
        add file [a, outside] "old"
        old <- B.readFile file
        assertBool "multi-buffer store" (B.length old > 65536)
        assertLabels file ((a, ["old"]) : (outside, ["old"]) : others)
        start <- getMonotonicTime
        editor sandbox file [a] (AddTag "first") (Just Staged) $ \owner -> do
          pending <- candidate file
          assertLabels pending ((a, ["old", "first"]) : (outside, ["old"]) : others)
          new <- B.readFile pending
          ready <- newEmptyMVar
          let readDuring count = do
                bytes <- maybe (assertFailure "live store disappeared") return =<< readStore Nothing file
                if bytes == new then return count else do
                  bytes @?= old
                  when (count == (0 :: Int)) (putMVar ready ())
                  threadDelay 500
                  readDuring (count + 1)
          withAsync (readDuring 0) $ \reader -> do
            timeout 5000000 (takeMVar ready) >>= (@?= Just ())
            release owner
            saved owner
            count <- maybe (assertFailure "reader missed replacement") return =<< timeout 5000000 (wait reader)
            B.readFile file >>= (@?= new)
            end <- getMonotonicTime
            return (show (2 + length others) ++ " records, " ++ show (B.length old) ++ " bytes, "
              ++ show count ++ " old snapshots then the new one in " ++ show (end - start) ++ " s including launch and hold")
  ]
