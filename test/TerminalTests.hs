{-# LANGUAGE OverloadedStrings #-}

module TerminalTests
  ( terminalTests, freshKeyHost, keepProgram
  -- Driving the dashboard, for the other terminal tests.
  , productExecutable, withProduct, withProductOn, withProductWindow, menu, promptBy, ask, question, confirmed, about, assertPublished, takesKeys
  , act, filterBy, toggleDirty, clearFilters, manualByMenu, addDashboardTag
  , settled, rowOf, numberedRows, jobAt, refreshes, readDetails, linesOfDetails, linesOfJournal, screenLineCount
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (AsyncCancelled(..), asyncThreadId, cancel, forConcurrently, race, wait, waitCatch, withAsync)
import Control.Concurrent.MVar (modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracket, finally, fromException, handle, onException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when, (<=<))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isHexDigit)
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import System.Directory hiding (createFileLink, executable)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))
import System.Info (os)
import Numeric (showFFloat)
import System.IO (hClose, hFlush, stdout)
import System.IO.Error (ioeGetErrorString)
import System.Process (CreateProcess(..), StdStream(..), createProcess, getPid, proc, readCreateProcessWithExitCode, withCreateProcess)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus)
import System.Posix.IO (OpenFileFlags(cloexec, noctty), OpenMode(ReadWrite), defaultFileFlags, fdToHandle, openFd)
import Data.Bits ((.&.))
import qualified Tags.Format as Tags
import System.Posix.Signals (Handler(Catch), installHandler, nullSignal, sigINT, sigKILL, signalProcess)
import Fixtures
import OS (getSingleChar)
import Publish.Decide (decide)
import Publish.Git (observe, openGitIn)
import qualified Publish.Git as Git
import Publish.Model
import qualified Publish.Run as PublishRun
import GHC.Clock (getMonotonicTime)
import GHC.Conc (BlockReason(BlockedOnMVar), ThreadStatus(..), threadStatus)
import Sandbox
import SandboxTests (alterations, faultyGit, leftNamed)
import Terminal
import Test.Tasty hiding (after)
import Test.Tasty.HUnit
import Test.Tasty.Providers (IsTest(..), singleTest, testFailed, testPassed)

-- | The other terminal tests are given, so that they belong to the same group.
terminalTests :: [TestTree] -> TestTree
terminalTests others = testGroup "terminal" $ (++ others)
  [ singleTest "the executable under test" Identity
  , testGroup "driver"
      [ testCase "a stale readiness notification cannot consume the next burst" $ withSandbox $ \sandbox ->
          -- The first burst has already been consumed. Deliver the notification at
          -- the actual read boundary. The peer releases a broken reader on its own.
          onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/bash"
            ["--noprofile", "--norc", "-c", "stty -echo && printf ready-now; if IFS= read -rt 3 x; then printf fresh; else printf rescue; fi"] $ \terminal -> do
              waitFor terminal "ready-now"
              before <- transcript terminal
              forM_ [65536, 1] $ \size -> do
                readReady terminal size
                transcript terminal >>= (@?= before)
              send terminal "go\r"
              readUpTo terminal "fr"
              transcript terminal >>= (@?= before <> "fr")
              waitFor terminal "fresh"
              waitExit terminal >>= (@?= ExitSuccess)
      , testCaseInfo "a full input queue preserves the unwritten suffix" $ heldInput False
      , testCaseInfo "a sender waiting for terminal space can be cancelled" $ heldInput True
      , testCase "reads while it waits, so that a program can write more than the terminal holds" $ withSandbox $ \sandbox ->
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
      , testCase "a program is signalled by its number only until it has been waited for" $ withSandbox $ \sandbox -> do
          let shell script = onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh" ["-c", script]
              owned = maybe (assertFailure "the driver lost its program") return <=< ownedProgram
          -- It ends by itself, and is waited for before the terminal is closed.
          shell "exit 3" $ \terminal -> do
            waitExit terminal >>= (@?= ExitFailure 3)
            ownedProgram terminal >>= (@?= Nothing)
          -- The terminal is closed first, and that ends it.
          shell "echo reading; read answer" $ \terminal -> do
            waitFor terminal "reading"
            _ <- owned terminal
            closeTerminal terminal
            forM_ [readReady terminal 1, send terminal "x", answerWith terminal "y"] $ \attempt -> do
              result <- try attempt :: IO (Either IOException ())
              case result of
                Left err -> ioeGetErrorString err @?= "the test terminal has been closed"
                Right () -> assertFailure "used a closed terminal"
            _ <- waitExit terminal
            ownedProgram terminal >>= (@?= Nothing)
          -- Nobody ends it but the driver, also when the test fails.
          left <- newIORef Nothing
          result <- try $ shell "trap '' HUP; echo reading; n=0; while [ $n -lt 1500 ]; do n=$((n+1)); sleep 0.02; done" $ \terminal -> do
            waitFor terminal "reading"
            owned terminal >>= writeIORef left . Just
            assertFailure "a failing test"
          case result of
            Left (HUnitFailure _ "a failing test") -> return ()
            other -> assertFailure (show (other :: Either HUnitFailure ()))
          let isGone = do
                pid <- readIORef left >>= maybe (assertFailure "it did not run") return
                gone <- try (signalProcess nullSignal pid) :: IO (Either IOException ())
                assertBool "the driver left its program behind" (isLeft gone)
          isGone
          -- The test is cancelled, as by a time limit, while the program runs, and after it was seen to have ended. Both
          -- times the state in question is reached first.
          let cancelledAt script reach = do
                reached <- newEmptyMVar
                withAsync (shell script (reach (putMVar reached))) $ \test ->
                  race (wait test) (takeMVar reached) >>= either (const (assertFailure "it was not cancelled")) (<$ cancel test)
          running <- cancelledAt "echo reading; n=0; while [ $n -lt 1500 ]; do n=$((n+1)); sleep 0.02; done" $ \tell terminal -> do
            waitFor terminal "reading"
            owned terminal >>= tell . Just
            waitFor terminal "what never comes"
          writeIORef left running
          isGone
          ended <- cancelledAt "exit 3" $ \tell terminal -> do
            _ <- waitExit terminal
            ownedProgram terminal >>= tell
            threadDelay 20000000
          ended @?= Nothing
          -- A start that fails has nothing to signal, and the next one works.
          failed <- try (onTerminal (productEnvironment sandbox) (sandboxRoot sandbox </> "there-is-none") "/bin/sh" ["-c", "exit 0"] (const (return ())))
          assertBool "a start in no directory" (isLeft (failed :: Either IOException ()))
          shell "exit 3" (\terminal -> waitExit terminal >>= (@?= ExitFailure 3))
      , testCase "programs that start together each run on a terminal of their own" $ withSandbox $ \sandbox ->
          -- All terminals of a round are closed before the next round opens any.
          forM_ [1 .. 3 :: Int] $ \_ -> do
            let several = 8
                names = ["program-" <> C.pack (show n) | n <- [1 .. several]]
            start <- meeting several
            allRun <- meeting several
            strangers <- newIORef []
            -- After a failure the driver interrupts whoever runs on the terminal. A stranger's own test then fails, too,
            -- and often sooner. So a stranger is written down before that, and is what the case reports.
            let report = readIORef strangers >>= assertEqual "terminals with somebody else's program" []
            places <- (`onException` report) $ forConcurrently (zip [1 ..] names) $ \(n, own) -> do
              start
              onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh"
                [ "-c", "echo \"$1 runs on $(tty) now\"; IFS= read -r line; echo \"$1 was told $line.\"; exit $2"
                , "sh", C.unpack own, show n ] $ \terminal -> do
                  -- Whoever reports here is compared before anything else. A wait for the right program would only be in
                  -- vain, and would not say who was here instead.
                  waitFor terminal " now"
                  reports <- plain <$> transcript terminal
                  let found = [(name, place) | [name, "runs", "on", place, "now"] <- map C.words (C.lines reports)]
                  unless (map fst found == [own]) $ do
                    atomicModifyIORef' strangers (\known -> ((own, map fst found) : known, ()))
                    assertFailure "somebody else's program"
                  allRun
                  -- Every program is alive at this moment and waits for its line.
                  send terminal ("a line for " <> own <> "\r")
                  waitFor terminal (own <> " was told a line for " <> own <> ".")
                  waitExit terminal >>= (@?= ExitFailure n)
                  text <- plain <$> transcript terminal
                  assertEqual "others on this terminal" [] [name | name <- names, name /= own, name `B.isInfixOf` text]
                  return (map snd found)
            length (nub (concat places)) @?= several
      , testCase "a terminal that a program runs on is not given to another one" $ withSandbox $ \sandbox ->
          onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh"
            ["-c", "echo \"on $(tty) now\"; IFS= read -r line; echo \"told $line.\"; exit 7"] $ \terminal -> do
              waitFor terminal " now"
              reports <- plain <$> transcript terminal
              place <- case [name | ["on", name, "now"] <- map C.words (C.lines reports)] of
                [name] -> return (C.unpack name)
                _      -> assertFailure (C.unpack reports)
              let trace = sandboxRoot sandbox </> "another-program"
                  -- Without the flag the suite would take the terminal for its own if it has none.
                  open = openFd place ReadWrite defaultFileFlags { noctty = True, cloexec = True } >>= fdToHandle
              ended <- bracket open hClose $ \taken ->
                launcher (UseHandle taken) ["/bin/sh", "-c", "echo another program; : > \"$1\"", "sh", trace]
              ran <- doesFileExist trace
              assertBool ("another program ran on the terminal of the first: " ++ show ended) (not ran)
              ended @?= (ExitFailure 126, "", "launcher: login_tty: Operation not permitted\n")
              send terminal "still here\r"
              waitFor terminal "told still here."
              waitExit terminal >>= (@?= ExitFailure 7)
      , testCase "a launcher that lacks a terminal or a program says so" $ withSandbox $ \sandbox -> do
          launcher CreatePipe ["/bin/sh", "-c", "echo it ran"]
            >>= (@?= (ExitFailure 126, "", "launcher: login_tty: Inappropriate ioctl for device\n"))
          launcher CreatePipe [] >>= (@?= (ExitFailure 126, "", "launcher: usage: --exec-on-terminal PROGRAM ARGUMENTS\n"))
          let missing = sandboxRoot sandbox </> "there-is-none"
          onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) missing [] $ \terminal -> do
            waitFor terminal ("launcher: " <> C.pack missing <> ": No such file or directory")
            waitExit terminal >>= (@?= ExitFailure 126)
      ]
  , testGroup "fresh key" (freshKeyCases Deployed)
  , testGroup "reader for Linux" (freshKeyCases ForLinux ++ boundaryCases)
  , publicationTests
  , isolationTests, cancelTests, scenarioTests, typeAheadTests, targetTests, previewTests, runTests, routeTests, unchangedTests, dashboardIntegrationTests, manualCollisions, publishTransportTests
  ]

-- The peer starts reading only after the driver has filled the input queue
-- and the sender has had to wait. Never assume a particular queue size.
heldInput :: Bool -> IO String
heldInput cancelling = withSandbox $ \sandbox -> do
  let root = sandboxRoot sandbox
      payload = C.unlines (map (C.pack . show) [1 .. 50000 :: Int])
      size = B.length payload
      script = unlines
        [ "stty raw -echo || exit 98"
        , "printf ready-now"
        , "n=0; while [ ! -f go ]; do n=$((n+1)); [ $n -lt 400 ] || exit 99; sleep .01; done"
        , if cancelling then "exit 0" else "exec head -c " ++ show size ++ " > received" ]
  onTerminal (productEnvironment sandbox) root "/bin/sh" ["-c", script] $ \terminal -> do
    waitFor terminal "ready-now"
    -- A blocking master could strand this test before it can release the peer.
    assertBool "driver master must be nonblocking" =<< masterNonblocking terminal
    rest <- writeAvailable terminal payload
    let accepted = size - B.length rest
        writeRest = if cancelling then send else answerWith
    assertBool "expected a prefix and a refusal" (accepted > 0 && accepted < size)
    assertBool "incorrect suffix" (rest == B.drop accepted payload)
    withAsync (writeRest terminal rest) $ \sender -> do
      eventually "the sender to wait for space" $ do
        state <- threadStatus (asyncThreadId sender)
        case state of
          ThreadBlocked BlockedOnMVar -> return (Just ())
          ThreadFinished -> assertFailure "sent everything without a reader"
          ThreadDied -> wait sender >> assertFailure "sender died"
          _ -> return Nothing
      when cancelling $ do
        cancel sender
        result <- waitCatch sender
        case result of
          Left err | Just AsyncCancelled <- fromException err -> return ()
          _ -> assertFailure ("expected a cancelled send, got " ++ show result)
      writeFile (root </> "go") ""
      -- If the peer fails first the driver still holds the slave. Check its
      -- exit and the delivered bytes before joining a potentially stuck sender.
      waitExit terminal >>= (@?= ExitSuccess)
      unless cancelling $ do
        received <- B.readFile (root </> "received")
        assertBool ("wrong input, received " ++ show (B.length received) ++ " bytes") (received == payload)
        wait sender
    return ("accepted " ++ show accepted ++ " of " ++ show size ++ " bytes before the first refusal")

-- | A place where the given number of threads meet: each goes on when all have come.
meeting :: Int -> IO (IO ())
meeting several = do
  come <- newMVar 0
  complete <- newEmptyMVar
  return $ do
    count <- modifyMVar come (\before -> return (before + 1, before + 1))
    when (count == several) (putMVar complete ())
    readMVar complete

-- | Starts @launch.c@ without the driver, with this as its standard input. How it ended, and what was written before or
-- instead of taking a terminal: its standard output and its messages.
launcher :: StdStream -> [String] -> IO (ExitCode, ByteString, ByteString)
launcher input arguments = do
  self <- getExecutablePath
  withCreateProcess (proc self ("--exec-on-terminal" : arguments))
    { std_in = input, std_out = CreatePipe, std_err = CreatePipe, close_fds = True, new_session = True } $
      \_ stdoutPipe stderrPipe process -> case (stdoutPipe, stderrPipe) of
        (Just o, Just e) -> do
          out <- B.hGetContents o
          err <- B.hGetContents e
          code <- awaitExit process
          return (code, out, err)
        _ -> assertFailure "no pipes for the launcher"

-- | Which read of a key is examined: the one that asks before a publication on this system, or the one for Linux, which
-- works here as well.
data Reader = Deployed | ForLinux

-- | Whether it asks the terminal if the question has arrived.
asks :: Reader -> Bool
asks ForLinux = True
asks Deployed = os == "linux"

-- | Waits until a key counts as the answer to the question that was read last.
waitQuestionSign :: Reader -> Terminal -> IO ()
waitQuestionSign reader = if asks reader then waitAnswered else waitKeySign

freshKeyCases :: Reader -> [TestTree]
freshKeyCases reader =
  [ testCase "keys typed while the program works do not answer" $ withHost reader $ \sandbox terminal -> do
      toTheHold terminal
      send terminal "yun\r"
      release sandbox
      staysOpen reader terminal 1
  , testCase "keys the program has already read into its buffer do not answer" $ withHost reader $ \sandbox terminal -> do
      waitFor terminal "two keys>"
      send terminal "acmessage\ryyuy"
      waitFor terminal "line \"message\""
      release sandbox
      staysOpen reader terminal 1
  , testCase "keys sent together with an answer do not answer the next question" $ withHost reader $ \sandbox terminal -> do
      toTheHold terminal
      release sandbox
      waitFor terminal "question 1>"
      waitQuestionSign reader terminal
      waitKeyRead terminal
      send terminal "uyyu"
      staysOpen reader terminal 2
  , testCase "a key typed before the question is on the screen does not answer it" $ withHost reader $ \sandbox terminal -> do
      -- The question is written, but this end does not read it: a terminal that is slow to show it.
      toTheHold terminal
      release sandbox
      _ <- eventually "the question being written" $ do
        there <- doesFileExist (sandboxRoot sandbox </> "written")
        return (if there then Just () else Nothing)
      send terminal "y"
      staysOpen reader terminal 1
  , testCase "a key sent at the sign of readiness counts, every time" $ withHost reader $ \sandbox terminal -> do
      toTheHold terminal
      release sandbox
      forM_ [1 .. 60 :: Int] $ \n -> do
        waitFor terminal ("question " <> C.pack (show n) <> ">")
        waitQuestionSign reader terminal
        send terminal "u"
        waitFor terminal ("answer " <> C.pack (show n) <> " Just 'u'")
  , testCase "the end of input is no key" $ withHost reader $ \sandbox terminal -> do
      toTheHold terminal
      release sandbox
      waitFor terminal "question 1>"
      waitQuestionSign reader terminal
      waitKeyRead terminal
      send terminal "\EOT"
      waitFor terminal "answer 1 Just '\\EOT'"
  , testGroup "in recorded order"
      [ testCaseInfo "a key sent during the hold, then a fresh one" $ recordedKeys reader DuringTheHold
      , testCaseInfo "a key sent while the prompt is written and unread, then a fresh one" $ recordedKeys reader WhileUnread
      , testCaseInfo "a fresh key alone" $ recordedKeys reader NoEarlyKey ]
  ]

-- | What a terminal can send around its answer. The program is at its question and waits for that answer; only the test
-- gives it.
boundaryCases :: [TestTree]
boundaryCases =
  [ waiting "the answer alone is no key" $ \terminal reports -> do
      answerWith terminal (B.concat reports)
      stillOpen terminal 1 >> counts terminal 1
  , waiting "a y before the answer" $ \terminal reports -> do
      send terminal "y"
      answerWith terminal (B.concat reports)
      stillOpen terminal 1 >> counts terminal 1
  , waiting "the answer to an earlier question, then y" $ \terminal earlier -> do
      answerWith terminal (B.concat earlier)
      counts terminal 1
      reports <- waitRequest terminal
      answerWith terminal (B.concat earlier) >> send terminal "y"
      stillOpen terminal 2
      answerWith terminal (B.concat (drop 1 earlier)) >> send terminal "y"
      answerWith terminal (B.concat reports)
      stillOpen terminal 2 >> counts terminal 2
  , waiting "function keys that look like a report, then y" $ \terminal reports -> do
      forM_ ["\ESC[1;2R", "\ESC[1;5R", "\ESCOR", "\ESC[2;2R", "\ESC[A"] $ \key -> send terminal key >> send terminal "y"
      stillOpen terminal 1
      answerWith terminal (B.concat reports)
      stillOpen terminal 1 >> counts terminal 1
  , waiting "an answer with a report missing, foreign, changed or exchanged, then y" $ \terminal reports -> do
      let (same, others) = span (== head' reports) reports
          exchanged = drop 1 same ++ take 1 others ++ take 1 same ++ drop 1 others
          middle = length reports `div` 2
      forM_ [ init reports, drop 1 reports, exchanged, init reports ++ ["\ESC[1;1R"]
            , take middle reports ++ ["\ESC[1;1R"] ++ drop middle reports, map (B.drop 1) reports, map (B.dropEnd 1) reports ] $ \wrong ->
        answerWith terminal (B.concat ("\ESC[1;1R" : wrong)) >> send terminal "y"
      stillOpen terminal 1
      answerWith terminal (B.concat reports)
      stillOpen terminal 1 >> counts terminal 1
  , waiting "an answer in single bytes, with keys between its reports" $ \terminal reports -> do
      forM_ reports $ \report -> do
        send terminal "y"
        forM_ (B.unpack report) (answerWith terminal . B.singleton)
      stillOpen terminal 1 >> counts terminal 1
  , waiting "a fresh key in one piece with the answer" $ \terminal reports -> do
      answerWith terminal ("y" <> B.concat reports <> "u")
      waitFor terminal "answer 1 Just 'u'"
  , testCase "no answer: refused, and the terminal is as it was" $ inShell $ \terminal _ -> do
      send terminal "yyy"
      isRefused terminal
  , testCase "a window that was made tiny gives another answer: refused" $ inShell $ \terminal reports -> do
      answerWith terminal (B.concat (map (const "\ESC[2;2R") reports)) >> send terminal "y"
      isRefused terminal
  , testCase "Ctrl-C while the question waits: no answer, and the terminal is as it was" $ inShell $ \terminal _ -> do
      interrupt terminal
      isBack terminal
      text <- plain <$> transcript terminal
      assertBool (C.unpack text) (not (any (`B.isInfixOf` text) ["answer 1", "refused 1"]))
  , waiting "a terminal that is closed while the question waits" $ \terminal _ -> closeTerminal terminal >> () <$ waitExit terminal
  , testCase "a terminal of unknown or tiny size is refused without a request" $ forM_ [(0, 0), (0, 100), (1, 100), (2, 15)] $ \size ->
      withHostIn (resized size) ForLinux $ \sandbox terminal -> do
        toTheHold terminal
        release sandbox
        waitFor terminal "refused 1 the size of the terminal is unknown or too small"
        text <- transcript terminal
        assertBool "it was asked" (not ("\ESC7" `B.isInfixOf` text))
  , testCase "the smallest size that will do" $ withHostIn (resized (2, 16)) ForLinux $ \sandbox terminal -> do
      toTheHold terminal
      release sandbox
      staysOpen ForLinux terminal 1
  ]
  where
    head' = foldr const ""

    waiting name action = testCase name $ withHost ForLinux (atTheQuestion action)

    atTheQuestion action sandbox terminal = do
      toTheHold terminal
      withholdAnswers terminal True
      release sandbox
      waitRequest terminal >>= action terminal

    stillOpen terminal n = do
      quietFor terminal 300
      text <- plain <$> transcript terminal
      assertBool ("the question was answered:\n" ++ C.unpack text)
        (not (any (\word -> (word <> C.pack (show (n :: Int))) `B.isInfixOf` text) ["answer ", "refused "]))

    counts terminal n = send terminal "u" >> waitFor terminal ("answer " <> C.pack (show (n :: Int)) <> " Just 'u'")

    -- Below a shell that stays when the program ends.
    inShell action = withHostIn (\command -> ["-c", "trap : INT; \"$@\"; echo '[back in the shell]'; read answer", "sh"] ++ command)
      ForLinux (atTheQuestion action)

    isRefused terminal = do
      waitFor terminal "refused 1 the terminal did not answer"
      waitLineRead terminal
      send terminal "\r"
      isBack terminal

    isBack terminal = do
      waitFor terminal "[back in the shell]"
      eventually "echo being on again" (echoing terminal >>= \on -> return (if on then Just () else Nothing))

    resized (rows, columns) command =
      ["-c", "stty rows " ++ show (rows :: Int) ++ " cols " ++ show (columns :: Int) ++ " && exec \"$@\"", "sh"] ++ command

-- | The question of Commit & Push itself, in the program under test. The index, HEAD, the references and the remote are
-- compared.
publicationTests :: TestTree
publicationTests = testGroup "publication question" $
  [ testCase "y while the end of the question is unread changes nothing, also after u" $ atTheMessage $ \sandbox repo terminal unchanged -> do
      let early = do
            readUpTo terminal "any other key = cancel"
            -- A read that does not wait for the terminal is ready now, and shows it by turning echo off.
            offOr 300 terminal
            send terminal "y"
            quietFor terminal 300
            unchanged
      send terminal "message\r" >> early
      waitQuestionSign Deployed terminal
      send terminal "u" >> early
      waitQuestionSign Deployed terminal
      publishesBoth sandbox repo terminal
  , testCase "a terminal of unknown size: refused where the terminal is asked, as before elsewhere" $ withSandbox $ \sandbox -> do
      repo <- changedRepo sandbox
      before <- snapshot sandbox (repoPath repo)
      withProductWindow 0 0 sandbox [] $ \terminal -> do
        menu terminal
        promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
        send terminal "message\r"
        if asks Deployed
          then do
            waitFor terminal "Commit & Push refused: the size of the terminal is unknown or too small.\nRepoConductor did not stage, commit or push."
            menu terminal
            snapshot sandbox (repoPath repo) >>= assertUnchanged "the repository" before
          else question terminal >> confirmed terminal >> assertPublished sandbox repo [("a", Modified)]
  ] ++ (if not (asks Deployed) then [] else
  [ testCase "y before the answer, the answer alone and an earlier answer change nothing, also after u" $ atTheMessage $ \sandbox repo terminal unchanged -> do
      withholdAnswers terminal True
      send terminal "message\r"
      first <- waitRequest terminal
      text <- plain <$> transcript terminal
      assertBool (C.unpack text) ("any other key = cancel: " `B.isSuffixOf` text)
      send terminal "y"
      quietFor terminal 300 >> unchanged
      answerWith terminal (B.concat first)
      quietFor terminal 300 >> unchanged
      send terminal "u"
      second <- waitRequest terminal
      answerWith terminal (B.concat first) >> send terminal "y"
      quietFor terminal 300 >> unchanged
      answerWith terminal (B.concat second)
      quietFor terminal 300 >> unchanged
      publishesBoth sandbox repo terminal
  , testCase "no answer: refused with the reason, and one that comes late does no harm" $ atTheMessage $ \sandbox repo terminal unchanged -> do
      withholdAnswers terminal True
      send terminal "message\r"
      late <- waitRequest terminal
      send terminal "y"
      waitFor terminal "Commit & Push refused: the terminal did not answer.\nRepoConductor did not stage, commit or push."
      menu terminal >> unchanged
      answerWith terminal (B.concat late)
      quietFor terminal 300 >> unchanged
      withholdAnswers terminal False
      takesKeys terminal
      _ <- ask terminal "message"
      send terminal "u" >> () <$ question terminal
      publishesBoth sandbox repo terminal
  ])
  where
    changedRepo sandbox = do
      repo <- newRepo sandbox "repo"
      write (repoPath repo) "a" "two\n"
      write (repoPath repo) "new" "x"
      return repo

    atTheMessage action = withSandbox $ \sandbox -> do
      repo <- changedRepo sandbox
      before <- snapshot sandbox (repoPath repo)
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
        action sandbox repo terminal (snapshot sandbox (repoPath repo) >>= assertUnchanged "the repository" before)

    publishesBoth sandbox repo terminal = do
      _ <- confirmed terminal
      assertPublished sandbox repo [("a", Modified), ("new", Added)]

    -- Waits without reading until echo is off, at most so many milliseconds.
    offOr milliseconds terminal = do
      on <- echoing terminal
      when (on && milliseconds > (0 :: Int)) $ threadDelay 5000 >> offOr (milliseconds - 5) terminal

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

-- | A statement for the log: which executable the terminal tests drive. It fails if the executable or Git cannot tell.
instance IsTest Identity where
  testOptions = return []
  run _ _ _ = withSandbox $ \sandbox -> do
    path <- productExecutable
    let quiet = (fixtureProcess path ["--version"]) { env = Just (productEnvironment sandbox), cwd = Just (sandboxRoot sandbox) }
    version <- readCreateProcessWithExitCode quiet ""
    hash <- readCreateProcessWithExitCode
      (fixtureProcess (realGit sandbox) ["hash-object", "--no-filters", path])
        { env = Just (productEnvironment sandbox), cwd = Just (sandboxRoot sandbox) } ""
    return $ case (version, hash) of
      ((ExitSuccess, said, ""), (ExitSuccess, listed, ""))
        | [name] <- lines said, [content] <- lines listed, length content == 40, all isHexDigit content ->
            testPassed (path ++ "\n" ++ name ++ ", content " ++ content)
      _ -> testFailed ("cannot identify " ++ path ++ ": --version " ++ show version ++ ", hash " ++ show hash)

-- | Starts the product on the sandbox's repositories, after checking that they are all inside.
withProduct :: Sandbox -> [String] -> (Terminal -> IO a) -> IO a
withProduct sandbox = withProductOn sandbox [] (scanRoot sandbox)

-- | The same below a shell that owns the terminal and stays when the product ends, as it is for a user.
underShell :: Sandbox -> (Terminal -> IO a) -> IO a
underShell sandbox = underShellBy sandbox []

-- | The same with a command before the product's.
underShellBy :: Sandbox -> [String] -> (Terminal -> IO a) -> IO a
underShellBy sandbox by action = do
  executable <- productExecutable
  requireSafeRepositories sandbox (productEnvironment sandbox) (scanRoot sandbox)
  onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh"
    (["-c", "trap : INT; \"$@\"; echo '[back in the shell]'; read answer", "sh"]
      ++ by ++ [executable, "--path", scanRoot sandbox]) action

-- | Runs a program on this terminal, in a process of its own, and kills it when the file @kill@ appears. It is the only
-- one that waits for the program, so the number it signals is the program's: it has just asked, and the program had not
-- ended. Nobody else can know that. @killed@ says that the signal was sent.
keepProgram :: FilePath -> [String] -> IO ()
keepProgram directory (executable : arguments) = do
  -- An interrupt is for the program. A handler, unlike ignoring it, is not passed on.
  _ <- installHandler sigINT (Catch (return ())) Nothing
  (_, _, _, program) <- createProcess (proc executable arguments)
  let watch = do
        asked <- doesFileExist (directory </> "kill")
        ended <- exitCode program
        case ended of
          Just _  -> return ()
          Nothing | asked -> do
            getPid program >>= mapM_ (signalProcess sigKILL)
            writeFile (directory </> "killed") ""
            () <$ awaitExit program
          Nothing -> threadDelay 5000 >> watch
  watch
keepProgram _ [] = ioError (userError "usage: --keep-program DIRECTORY PROGRAM ARGUMENTS")

-- | The same with further environment variables, which take precedence, and another scan root.
withProductOn :: Sandbox -> [(String, String)] -> FilePath -> [String] -> (Terminal -> IO a) -> IO a
withProductOn sandbox more root arguments action = do
  executable <- productExecutable
  let environment = more ++ [variable | variable@(name, _) <- productEnvironment sandbox, name `notElem` map fst more]
  requireSafeRepositories sandbox environment (if isAbsolute root then root else sandboxRoot sandbox </> root)
  onTerminal environment (sandboxRoot sandbox) executable (["--path", root] ++ arguments) action

-- ---------------------------------------------------------------------------
-- A small program around the product's fresh-key read

-- | Reads two keys and a line as the dashboard does, works until the file @go@ exists, then asks question after
-- question until one is answered with something other than @u@.
freshKeyHost :: (IO () -> IO (Either String (Maybe Char))) -> FilePath -> IO ()
freshKeyHost reader directory = do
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
      answer <- reader $ do
        putStr ("question " ++ show n ++ "> ")
        hFlush stdout
        note ("prompt " ++ show n ++ " written")
        writeFile (directory </> "written") ""
      case answer of
        -- It goes on after that, because GHC's runtime puts the terminal in order when a program ends.
        Left why -> putStrLn ("refused " ++ show n ++ " " ++ why) >> () <$ getLine
        Right key -> do
          note ("prompt " ++ show n ++ " answered by " ++ show key)
          putStrLn ("answer " ++ show n ++ " " ++ show key)
          when (key == Just 'u') (questions (n + 1))
    -- The clock is the machine's, so these times can be compared with the driver's.
    note what = getMonotonicTime >>= \now -> appendFile (directory </> "events") (show (now, "program: " ++ what) ++ "\n")

withHost :: Reader -> (Sandbox -> Terminal -> IO a) -> IO a
withHost reader action = withSandbox $ \sandbox -> do
  self <- getExecutablePath
  onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) self (hostArguments reader sandbox) (action sandbox)

-- | The same with a shell that gets these arguments, made from the host's command.
withHostIn :: ([String] -> [String]) -> Reader -> (Sandbox -> Terminal -> IO a) -> IO a
withHostIn shell reader action = withSandbox $ \sandbox -> do
  self <- getExecutablePath
  onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh" (shell (self : hostArguments reader sandbox)) (action sandbox)

hostArguments :: Reader -> Sandbox -> [String]
hostArguments reader sandbox = [case reader of { Deployed -> "--fresh-key-host"; ForLinux -> "--linux-key-host" }, sandboxRoot sandbox]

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
staysOpen :: Reader -> Terminal -> Int -> IO ()
staysOpen reader terminal n = do
  waitFor terminal ("question " <> number <> ">")
  quietFor terminal 300
  text <- plain <$> transcript terminal
  assertBool ("earlier keys answered the question:\n" ++ C.unpack text) (not (("answer " <> number) `B.isInfixOf` text))
  waitQuestionSign reader terminal
  waitKeyRead terminal
  send terminal "y"
  waitFor terminal ("answer " <> number <> " Just 'y'")
  where number = C.pack (show n)

data EarlyKey = DuringTheHold | WhileUnread | NoEarlyKey
  deriving Eq

-- | One question with an early @y@ and a fresh @u@, and the order in which things happened as seen from both ends. Only
-- the fresh key can bring up the second question, so a late answer by the early key is not taken for it.
--
-- The order says how a case came to its end. It does not say when a byte arrived in the terminal's queue, and echo
-- going off does not say that anybody saw the prompt. If echo changes around the early key, it is not known which of
-- the two was first, and the case fails as undecided.
recordedKeys :: Reader -> EarlyKey -> IO String
recordedKeys reader early = withHost reader $ \sandbox terminal -> do
  events <- newIORef []
  let note what = getMonotonicTime >>= \now -> modifyIORef' events ((now, "driver: " ++ what) :)
      noted key what = do
        before <- echoing terminal
        send terminal key
        after <- echoing terminal
        note (what ++ " sent, echo " ++ shown before ++ " before and " ++ shown after ++ " after")
        return (before, after)
      shown on = if on then "on" else "off"
      record = do
        ours <- readIORef events
        there <- doesFileExist (sandboxRoot sandbox </> "events")
        theirs <- if there then map read . lines . C.unpack <$> B.readFile (sandboxRoot sandbox </> "events") else return []
        let ordered = sortOn fst (reverse ours ++ theirs)
        return (unlines [ showFFloat (Just 2) ((time - fst (head' ordered)) * 1000) " ms  " ++ what | (time, what) <- ordered ])
      head' = foldr const (0, "")
      withRecord = handle $ \(HUnitFailure place why) -> record >>= \order -> throwIO (HUnitFailure place (why ++ "\nin this order:\n" ++ order))
  withRecord $ do
    toTheHold terminal
    note "the program is at the hold"
    during <- if early == DuringTheHold then noted "y" "early y" else return (True, True)
    assertEqual "echo around a key during the hold" (True, True) during
    note "the hold is released"
    release sandbox
    unread <- if early /= WhileUnread then return Nothing else do
      eventually "the question being written" $ appeared (sandboxRoot sandbox </> "written")
      note "the prompt is known to be written, and unread"
      Just <$> noted "y" "early y"
    note "the driver begins to read"
    waitFor terminal "question 1>"
    note "the prompt is read"
    waitQuestionSign reader terminal
    note "a single key is read"
    _ <- noted "u" "fresh u"
    waitForAll terminal ["answer 1 Just 'u'", "question 2>"]
    waitQuestionSign reader terminal
    note "the second question reads a key"
    send terminal "y"
    waitFor terminal "answer 2 Just 'y'"
    case unread of
      Just (before, after) | before /= after -> assertFailure "undecided: echo changed while the early key was sent"
      _ -> return ()
  record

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
question terminal = waitFor terminal "any other key" >> waitQuestionSign Deployed terminal >> waitKeyRead terminal >> C.lines <$> screen terminal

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
      let path = home sandbox </> ".config" </> "repoconductor" </> "tags.shi"
      requireInside sandbox "tags" path
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        doesPathExist (takeDirectory path) >>= (@?= False)
        addDashboardTag terminal "local"
        actual <- B.readFile path >>= either assertFailure return . Tags.decodeStore
        case Tags.records actual of
          [Tags.Bound owner _ ["local"]] -> owner @?= repoPath repo
          other -> assertFailure ("unexpected local tags " ++ show other)
        status <- getFileStatus path
        fileMode status .&. 0o777 @?= 0o600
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
  , testCase "a safety probe that fails starts neither the product nor its Git" $ withSandbox $ \sandbox -> do
      _ <- newRepo sandbox "single"
      let starts = [\with -> withProduct with [], underShell, \with -> withSizedProduct with []]
          notARepository = "echo 'fatal: not a git repository (or any of the parent directories): .git' >&2; exit 128"
      forM_ [ ("git-no-top", "--show-toplevel", "exit 70"), ("git-lookalike", "--show-toplevel", notARepository)
            , ("git-no-addresses", "--get-regexp", "exit 70"), ("git-cut-addresses", "--get-regexp", "printf remote.origin.url; exit 0") ] $
        \(name, query, fault) -> do
          broken <- faultyGit sandbox name query fault
          forM_ starts $ \start -> do
            result <- try (start broken menu)
            case result of
              Left (OutsideSandbox _) -> return ()
              Right ()                -> assertFailure ("the product was started after " ++ show fault)
      recordedCalls sandbox >>= (@?= [])
      listDirectory (home sandbox) >>= (@?= [])
      forM_ starts $ \start -> start sandbox menu
      recordedCalls sandbox >>= assertBool "the product itself was not started" . not . null
  ]

cancelledNotice :: ByteString
cancelledNotice = "Commit & Push cancelled.\nRepoConductor did not stage, commit or push."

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
            waitFor terminal "no message.\nRepoConductor did not stage, commit or push."
            menu terminal
            takesKeys terminal
          forM_ ["\r", "n", "\EOT", "Y", " ", "\ESC"] $ \key -> do
            text <- ask terminal "message"
            assertBool (show text) ("Will be changed (1):" `elem` text)
            send terminal key
            waitFor terminal cancelledNotice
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
          waitFor terminal cancelledNotice
          menu terminal
          quietFor terminal 100
          text <- screen terminal
          assertBool (show (key, text)) (not ("(M)anual" `B.isInfixOf` text) && "RepoConductor did not stage, commit or push." `B.isInfixOf` text)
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
          waitFor terminal cancelledNotice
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
        text <- checkedPreview sandbox (untouched sandbox (map repoPath [one, two, clean]) (ask terminal "Fix both"))
        calls <- recordedCalls sandbox
        let expected =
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
        let visited = sort [directory | Call directory ["rev-parse", "--show-toplevel"] <- calls]
        assertEqual ("tracked preview began observing each candidate: " ++ show calls)
          (sort (map repoPath [one, two, clean])) visited
        assertEqual ("tracked preview Git calls: " ++ show calls) expected text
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
        _ <- checkedPreview sandbox (ask terminal "message")
        send terminal "u"
        text <- checkedPreview sandbox (question terminal)
        assertBool (show text) (any ("Untracked files are INCLUDED" `B.isInfixOf`) text)
        last text @?= "Publish 2 repositories, untracked files included? y = yes, u = leave untracked files out, any other key = cancel: "
        about "one" text @?= ["main -> origin/main", "new commit, 3 paths:", "  modified      a", "  modified      b", "  added         new  (untracked)"]
        _ <- confirmed terminal
        assertPublished sandbox one [("a", Modified), ("b", Modified), ("new", Added)]
        assertPublished sandbox two [("a", Modified), ("b", Modified), ("c", Deleted), ("new", Added)]
        fixtureGit sandbox (repoPath one) ["status", "--porcelain", "--ignored"] >>= (@?= "!! ignored")
        write (repoPath one) "a" "again\n"
        write (repoPath one) "newer" "x"
        next <- checkedPreview sandbox (ask terminal "message")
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
      repo <- conflictAhead sandbox "chain" inForeground
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        filterBy terminal "n" "chain"
        act terminal "f"
        forM_ [return (), write (repoPath repo) "b" "edited\n"] $ \further -> do
          () <- further
          text <- untouched sandbox [repoPath repo] (ask terminal "message")
          about "chain" text @?= ["skipped: behind its upstream by 1 commit; pull first"]
          last text @?= "Nothing to publish. u = include untracked files, any other key = back: "
          untouched sandbox [repoPath repo] $ send terminal "y" >> waitFor terminal cancelledNotice >> menu terminal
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
        text <- checkedPreview sandbox (untouched sandbox all' (ask terminal "message"))
        about "merging" text @?= [unresolved, "merge in progress (MERGE_HEAD)"]
        about "picking" text @?= [unresolved, "cherry-pick in progress (CHERRY_PICK_HEAD)"]
        about "popping" text @?= [unresolved]
        about "done" text @?= ["refused: merge in progress (MERGE_HEAD)"]
        send terminal "n" >> menu terminal
        mapM_ (resolve sandbox) [merging, picking, popping]
        next <- checkedPreview sandbox (untouched sandbox all' (ask terminal "message"))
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

    -- For a repository that the program fetches or pulls into before all of it is compared: Git's maintenance still
    -- runs, but it is over when the command returns.
    inForeground = [["maintenance.autoDetach", "false"], ["gc.autoDetach", "false"]]

    chain settings operation abort = withSandbox $ \sandbox -> do
      repo <- conflictAhead sandbox "chain" (settings ++ inForeground)
      let path = repoPath repo
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- remoteReferences sandbox (repoRemote repo)
        act terminal "p"
        text <- untouched sandbox [path] (ask terminal "message")
        about "chain" text @?= ["refused: 1 path with unresolved conflicts: a", operation]
        untouched sandbox [path] $ send terminal "y" >> waitFor terminal cancelledNotice >> menu terminal
        resolve sandbox path
        next <- untouched sandbox [path] (ask terminal "message")
        about "chain" next @?= ["refused: " <> operation]
        untouched sandbox [path] $ send terminal "y" >> waitFor terminal cancelledNotice >> menu terminal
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

-- | Include every candidate and its recorded invocations if the acquisition
-- exception recurs, even when the scenario would stop at its first assertion.
checkedPreview :: Sandbox -> IO [ByteString] -> IO [ByteString]
checkedPreview sandbox readPreview = do
  text <- readPreview
  when (any ("<<loop>>" `B.isInfixOf`) text) $ do
    calls <- recordedCalls sandbox
    assertFailure ("Preview:\n" ++ C.unpack (C.unlines text) ++ "Recorded Git calls:\n" ++ show calls)
  return text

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
          duringManualAndRefresh sandbox terminal "hold-manual" "qacmessage\ry" "qacmessage\ry\r"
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
  , testCase "failed Manual and its held refresh discard busy keys and keep the marked report" $
      withSandbox $ \sandbox -> do
        repo <- mixed sandbox "repo"
        let burst = "qacbusy publish message\ry\r"
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          before <- snapshot sandbox (repoPath repo)
          forgetCalls sandbox
          duringManualAndRefresh sandbox terminal failingManual burst burst
          waitFor terminal "(Q)uit"
          waitKeySign terminal
          settled terminal ["repo | Manual | err", "fatal: held Manual failed on purpose", "Exited with status 37"]
          checkRow terminal "repo" "err"
          frame <- screen terminal
          assertBool (C.unpack frame) (not (any (`B.isInfixOf` frame)
            ["(M)anual", "Message:", "Reading the repositories", "Commit & Push:", "Thank you"]))
          send terminal "a"
          waitFor terminal "(C)ommit & Push"
          waitKeyRead terminal
          send terminal "x" >> menu terminal
          settled terminal ["repo | Manual | err", "held Manual failed on purpose"]
          readDetails terminal ["repo | Manual | err", "stderr | fatal: held Manual failed on purpose", "Exited with status 37"]
          send terminal "d" >> menu terminal
          refreshes sandbox >>= (@?= [repoPath repo])
          calls <- recordedCalls sandbox
          publishWrites calls @?= []
          snapshot sandbox (repoPath repo) >>= assertUnchanged "the repository after busy input and fresh navigation" before
  , testCase "a held Manual that nobody releases is not taken for one that failed on purpose" $
      withSandbox $ \sandbox -> do
        _ <- mixed sandbox "repo"
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          limitHolds sandbox 3
          holdCommand sandbox "manual"
          manualByMenu terminal failingManual
          settled terminal ["repo | Manual | err", "Exited with status 97"]
          forM_ [stillHeld, endedByRelease] $ \check -> do
            result <- try (check sandbox "manual")
            case result of
              Left (HUnitFailure _ _) -> return ()
              Right ()                -> assertFailure "the hold that ran out counted as one in force or released"
  , testCase "the same keys in one burst before the program reads" $ typedAhead $ \_ terminal -> do
      promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
      send terminal "message\ry"
  , testCase "a key left over in the program's buffer does not reach the main menu after a cancel" $ withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      withProduct sandbox [] $ \terminal -> do
        menu terminal
        before <- snapshot sandbox (repoPath repo)
        -- The line and q arrive together. A q left in the buffer would end the program.
        promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
        send terminal "message\rq"
        _ <- question terminal
        send terminal "n"
        waitFor terminal cancelledNotice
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
      waitQuestionSign Deployed terminal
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
          waitQuestionSign Deployed terminal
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
      stillHeld sandbox "status"
      releaseCommand sandbox "status"
      endedByRelease sandbox "status"

    failingManual = "hold-manual || exit; printf 'fatal: held Manual failed on purpose\\n' >&2; exit 37"

    -- Types while a Manual command runs and again while the refresh after it runs. Both are held by the test, both
    -- times the keys are known to have been sent during the hold, and both end because the test lets them go.
    duringManualAndRefresh sandbox terminal command first second = do
      forM_ ["manual", "status"] (holdCommand sandbox)
      promptBy terminal [("a", "(M)anual"), ("m", "Command:")]
      send terminal (command <> "\r")
      _ <- waitHeld sandbox "manual" 1
      send terminal first
      stillHeld sandbox "manual"
      releaseCommand sandbox "manual"
      endedByRelease sandbox "manual"
      waitHeld sandbox "status" 1 >>= (@?= [scanRoot sandbox </> "repo"])
      send terminal second
      stillHeld sandbox "status"
      releaseCommand sandbox "status"
      endedByRelease sandbox "status"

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
        waitQuestionSign Deployed terminal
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
        untouched sandbox [repoPath outer] $ send terminal "y" >> waitFor terminal cancelledNotice >> menu terminal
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
          ["refused: changed since the preview", "  now also: added         deep/three  (untracked)"]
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
        _ <- reported terminal
        report <- linesOfDetails terminal
        after <- mapM (snapshot sandbox . repoPath . snd) waiting
        forM_ (zip3 waiting before after) $ \(((name, _, _, _), repo), old, new) -> do
          assertUnchanged name old new
          (name, take 1 (about (C.pack (takeFileName (repoPath repo))) report))
            @?= (name, ["refused: changed since the preview"])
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
        before <- recordedCalls sandbox
        forM_ ["d","n","p","j","j"] $ \key -> send terminal key >> menu terminal
        reportOn terminal >>= (@?= report)
        send terminal "x" >> menu terminal
        reportOn terminal >>= (@?= [])
        settled terminal ["repo | Commit & Push", "and pushed to origin/main"]
        recordedCalls sandbox >>= (@?= before)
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
        take 2 said @?= ["committed " <> B.take 10 new <> ", push failed, remote state unknown", "  check the destination before retrying"]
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
        forgetCalls sandbox
        act terminal "f"
        calls <- recordedCalls sandbox
        [p | Call p ["fetch"] <- calls] @?= [repoPath repo]
        doesFileExist given >>= (@?= False)
      -- Check the same detector on a deliberately inheriting launch.
      onTerminal (productEnvironment sandbox) (repoPath repo) (sandboxRoot sandbox </> "bin/git") ["--version"] $ \terminal -> do
        waitFor terminal "git version"
        waitExit terminal >>= (@?= ExitSuccess)
      B.readFile given >>= (@?= "--version\n")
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
  , testCase "RepoConductor is killed while a hook holds a commit with untracked files" $ stopped keeper killIt $ \sandbox repo before -> do
      hookEnded (repoPath repo)
      leftNamed sandbox (repoPath repo) before
  , testCase "Ctrl-C while a hook holds a commit with untracked files" $ stopped (const (return [])) interruptIt $ \sandbox repo before -> do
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
      writeFile (sandboxRoot sandbox </> "kill") ""
      waitFor terminal "[back in the shell]"
      killed <- doesFileExist (sandboxRoot sandbox </> "killed")
      assertBool "RepoConductor ended before it was killed" killed
      letGo sandbox
      hookEnded (scanRoot sandbox </> "repo")
    keeper sandbox = (\self -> [self, "--keep-program", sandboxRoot sandbox]) <$> getExecutablePath
    interruptIt _ terminal = interrupt terminal >> waitFor terminal "[back in the shell]"

    -- What is left in the index must be named by the next preview, in a new RepoConductor.
    stopped :: (Sandbox -> IO [String]) -> (Sandbox -> Terminal -> IO ()) -> (Sandbox -> Repo -> CommitId -> IO ()) -> Assertion
    stopped by stop check = withSandbox $ \sandbox -> do
      repo <- mixed sandbox "repo"
      holdingHook sandbox (repoPath repo) "exit 1"
      before <- fixtureGit sandbox (repoPath repo) ["rev-parse", "HEAD"]
      command <- by sandbox
      underShellBy sandbox command $ \terminal -> do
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
    let rows = do
          table <- screen terminal >>= numberedRows
          let row number name = sequence
                [ (actual @?= number) >> return fields | actual : fields@(first:_) <- table, first == name ]
          (,) <$> row "1" "alpha" <*> row "2" "beta"
    menu terminal
    rows >>= (@?= ([["alpha", "main", "ok"]], [["beta", "main", "ok"]]))
    act terminal "f"
    rows >>= (@?= ([["alpha", "main", "behind", "1"]], [["beta", "main", "ok"]]))
    act terminal "p"
    rows >>= (@?= ([["alpha", "main", "ok"]], [["beta", "main", "ok"]]))
    B.readFile (repoPath alpha </> "a") >>= (@?= "theirs\n")
    promptBy terminal [("a", "(S)witch"), ("s", "Branch:")]
    send terminal "side\r" >> menu terminal
    let side name more = C.words name ++ ["side", "no", "upstream", "-", "-"] ++ more
    rows >>= (@?= ([side "alpha" []], [side "beta" []]))
    fixtureGit sandbox (repoPath beta) ["symbolic-ref", "HEAD"] >>= (@?= "refs/heads/side")
    filterBy terminal "n" "!beta alp"
    rows >>= (@?= ([side "alpha" []], []))
    promptBy terminal [("a", "(M)anual"), ("m", "Command:")]
    send terminal "echo x > made\r" >> menu terminal
    mapM (\repo -> doesFileExist (repoPath repo </> "made")) [alpha, beta] >>= (@?= [True, False])
    send terminal "u" >> menu terminal
    rows >>= (@?= ([side "alpha" ["1"]], []))
    promptBy terminal [("t", "(A)dd"), ("a", "Tag:")]
    send terminal "work\r" >> menu terminal
    clearFilters terminal
    rows >>= (@?= ([side "alpha" ["1", "work"]], [side "beta" []]))
    filterBy terminal "t" "work"
    rows >>= (@?= ([side "alpha" ["1", "work"]], []))
    clearFilters terminal
    promptBy terminal [("t", "(A)dd"), ("a", "Tag:")]
    send terminal "all\r" >> menu terminal
    promptBy terminal [("t", "(A)dd"), ("r", "Tag:")]
    send terminal "work\r" >> menu terminal
    rows >>= (@?= ([side "alpha" ["1", "all"]], [side "beta" ["all"]]))
    filterBy terminal "b" "side"
    send terminal "t" >> waitFor terminal "(C)lear" >> waitKeyRead terminal
    send terminal "c" >> menu terminal
    rows >>= (@?= ([side "alpha" ["1"]], [side "beta" []]))
    -- A branch without an upstream is not known to be in order, so Dirty shows it; one in sync it hides.
    toggleDirty terminal
    rows >>= (@?= ([side "alpha" ["1"]], [side "beta" []]))
    _ <- fixtureGit sandbox (repoPath beta) ["switch", "-q", "main"]
    send terminal "u" >> menu terminal
    rows >>= (@?= ([side "alpha" ["1"]], []))
    send terminal "q"
    waitExit terminal >>= (@?= ExitSuccess)

toggleDirty :: Terminal -> IO ()
toggleDirty terminal = do
  send terminal "f" >> waitFor terminal "(D)irty" >> waitKeyRead terminal
  send terminal "d" >> menu terminal

clearFilters :: Terminal -> IO ()
clearFilters terminal = do
  send terminal "f" >> waitFor terminal "(A)ll" >> waitKeyRead terminal
  send terminal "a" >> menu terminal

-- ---------------------------------------------------------------------------
-- Settled action results and refresh scope

dashboardIntegrationTests :: TestTree
dashboardIntegrationTests = testGroup "settled dashboard"
  [ testCase "short ready frames keep a marked row, current causes and the real selected count" $
      forM_ [False, True] $ \debug -> forM_ [11, 12] $ \height ->
        forM_ [False, True] $ \many -> withSandbox $ \sandbox -> do
          first <- newRepo sandbox "alpha"
          when many $ forM_ [1 .. 7 :: Int] $ \number -> void (newRepo sandbox ("second-" ++ show number))
          let marker = sandboxRoot sandbox </> "force-status"
              manual = "case $PWD in */alpha) echo index-blocked >&2; exit 29;; esac"
          installGitWrapper sandbox
            [ "case $PWD in */alpha) if [ \"$1\" = status ] && [ -f \"$root/force-status\" ]; then"
            , "  echo 'fatal: status-blocked' >&2; exit 67; fi;; esac" ]
          withProductWindow height 120 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            manualByMenu terminal manual
            settled terminal ["alpha | Manual | err | index-blocked", "(D)etails"]
            writeFile marker ""
            send terminal "u" >> menu terminal
            settled terminal ["alpha | Manual | err | index-blocked", "alpha | Status | err | fatal: status-blocked"]
            let checkFrame expected = do
                  frame <- screen terminal
                  table <- numberedRows frame
                  let lines' = C.lines frame
                  assertBool (C.unpack frame) (screenLineCount 120 frame < height)
                  assertBool (C.unpack frame) (any (\row -> take 2 row == ["1", "alpha"] && "err" `elem` row) table)
                  if expected > length table
                    then assertBool (C.unpack frame) (("Showing " <> C.pack (show (length table)) <> " of "
                      <> C.pack (show expected) <> " selected repositories") `elem` lines')
                    else assertBool (C.unpack frame) (not (any (B.isPrefixOf "Showing ") lines'))
            checkFrame (if many then 8 else 1 :: Int)
            checkRow terminal "alpha" "main"
            readDetails terminal ["alpha | Manual | err", "index-blocked", "alpha | Status | err", "status-blocked"]
            send terminal "d" >> menu terminal
            checkFrame (if many then 8 else 1 :: Int)
            when many $ do
              filterBy terminal "n" "alpha"
              checkFrame 1
              clearFilters terminal
              checkFrame 8
            removeFile marker
            forgetCalls sandbox
            send terminal "u" >> menu terminal
            recovered <- screen terminal
            assertBool (C.unpack recovered) ("alpha | Manual | err | index-blocked" `B.isInfixOf` recovered
              && not ("alpha | Status | err" `B.isInfixOf` recovered))
            targetCalls <- refreshes sandbox
            assertBool "the fresh next Update reached the repository" (repoPath first `elem` targetCalls)
  , testCase "a compact publish failure and its notice fit the short ready frame" $
      forM_ [False, True] $ \debug -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let path = repoPath repo
        write path "a" "modified\n"
        writeHook (path </> ".git") "pre-commit" ["echo 'fatal: hook-blocked' >&2; exit 1"]
        before <- snapshot sandbox path
        withProductWindow 11 120 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          _ <- ask terminal "blocked"
          forgetCalls sandbox
          _ <- confirmed terminal
          settled terminal ["alpha | Commit & Push | err", "hook-blocked", "(D)etails"]
          checkRow terminal "alpha" "err"
          ready <- screen terminal
          assertBool (C.unpack ready) (screenLineCount 120 ready < 11)
          readDetails terminal ["Commit & Push:", "commit not created", "fatal: hook-blocked"]
          send terminal "d" >> menu terminal
          snapshot sandbox path >>= assertUnchanged "index, worktree and refs" before
          calls <- recordedCalls sandbox
          publishWrites calls @?= [["commit", "-a", "-m", "blocked"]]
          send terminal "q"
          waitExit terminal >>= (@?= ExitSuccess)
  , testCase "mixed real fetch keeps the specific failure through Update and clears it on a relevant retry" $
      withSandbox $ \sandbox -> do
        good <- newRepo sandbox "good-fetch"
        bad <- newRepo sandbox "bad-fetch"
        advanceRemote sandbox good "upstream\n"
        _ <- fixtureGit sandbox (repoPath bad)
          ["remote", "set-url", "origin", sandboxRoot sandbox </> "missing-remote-witness"]
        withProduct sandbox ["--jobs", "1"] $ \terminal -> do
          menu terminal
          forgetCalls sandbox
          holdCommand sandbox "fetch"
          send terminal "a" >> waitFor terminal "(F)etch" >> waitKeyRead terminal
          send terminal "f"
          flip finally (releaseCommand sandbox "fetch") $ do
            waitForAll terminal ["Fetching", "wait", "run"]
            [running] <- waitHeld sandbox "fetch" 1
            callsWhileHeld <- recordedCalls sandbox
            [p | Call p ["fetch"] <- callsWhileHeld] @?= [running]
            -- A previous frame can contain "wait" while the new frame
            -- is still arriving. Judge both jobs in the same frame.
            busy <- eventually "both fetch jobs on screen" $ do
              quietFor terminal 2
              frame <- screen terminal
              return (if all (`B.isInfixOf` frame) ["Fetching", "wait", "run"] then Just frame else Nothing)
            table <- numberedRows busy
            map (take 2) table @?= [["1", "bad-fetch"], ["2", "good-fetch"]]
            forM_ (zip [bad, good] table) $ \(repo, fields) ->
              assertBool (C.unpack busy) ((if repoPath repo == running then "run" else "wait") `elem` fields)
          menu terminal
          settled terminal ["bad-fetch | Fetch | err", "missing-remote-witness", "does not appear to be a git repository"]
          checkRow terminal "bad-fetch" "err"
          checkRow terminal "good-fetch" "1"
          fixtureGit sandbox (repoPath good) ["rev-list", "--count", "HEAD..origin/main"] >>= (@?= "1")
          refreshes sandbox >>= (@?= sort (map repoPath [bad, good]))
          send terminal "u" >> menu terminal
          settled terminal ["bad-fetch | Fetch | err", "missing-remote-witness"]
          _ <- fixtureGit sandbox (repoPath bad) ["remote", "set-url", "origin", repoRemote bad]
          filterBy terminal "n" "bad-fetch"
          act terminal "f"
          checkActionSucceeded terminal "bad-fetch" "Fetch"
          frame <- screen terminal
          assertBool (C.unpack frame) (not ("missing-remote-witness" `B.isInfixOf` frame))
  , testCase "a real divergent pull leaves the conflicted index and the stdout cause" $
      withSandbox $ \sandbox -> do
        repo <- conflictAhead sandbox "merging" [["pull.rebase", "false"]]
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          act terminal "p"
          settled terminal ["merging | Pull | err", "stdout | CONFLICT"]
          checkRow terminal "merging" "err"
          stages <- fixtureGit sandbox (repoPath repo) ["ls-files", "-u"]
          length (C.lines stages) @?= 3
  , testCase "a noisy divergent pull preserves the real Git cause between output cuts" $
      forM_ [False, True] $ \debug -> withSandbox $ \sandbox -> do
        repo <- conflictAhead sandbox "alpha" [["pull.rebase", "false"]]
        let path = repoPath repo
            cause = "CONFLICT (content): Merge conflict in a"
        installGitWrapper sandbox
          [ "if [ \"$1\" = pull ]; then"
          , "  head -c 19000 /dev/zero | tr '\\000' z; printf '\\n'"
          , "  status=0; \"$root/bin/git-recorder\" \"$@\" > \"$root/pull-stdout\" || status=$?"
          , "  printf '%s' \"$status\" > \"$root/pull-code\"; cat \"$root/pull-stdout\""
          , "  for step in 1 2 3 4 5 6 7; do printf '! update step %s\\n' \"$step\"; done"
          , "  head -c 20000 /dev/zero | tr '\\000' z; printf '\\nstdout tail witness\\n'"
          , "  exit \"$status\"; fi"
          , "if [ \"$1\" = status ] && [ -f \"$root/pull-code\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\"; : > \"$root/refreshed\"; exit 0; fi" ]
        withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          forgetCalls sandbox
          act terminal "p"
          settled terminal ["alpha | Pull | err", "CONFLICT (content)"]
          checkRow terminal "alpha" "err"
          frame <- screen terminal
          assertBool (C.unpack frame) (screenLineCount 80 frame <= 13 && any
            (\row -> all (`B.isInfixOf` row) ["alpha | Pull | err", "CONFLICT (content)"]) (C.lines frame))
          B.readFile (sandboxRoot sandbox </> "pull-code") >>= (@?= "1")
          actual <- B.readFile (sandboxRoot sandbox </> "pull-stdout")
          assertBool (C.unpack actual) (cause `elem` C.lines actual)
          fixtureGit sandbox path ["ls-files", "--unmerged"] >>= ((@?= 3) . length . C.lines)
          doesFileExist (sandboxRoot sandbox </> "refreshed") >>= (@?= True)
          refreshes sandbox >>= (@?= [path])
          readDetails terminal ["stdout | " <> cause, "output truncated", "stdout | stdout tail witness", "Exited with status 1"]
  , testCase "only authentic diagnostic starts compete for the compact report" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let root = sandboxRoot sandbox
            forceStatus = root </> "force-status"
            reason = "fatal: unable to open settings"
            tailCue = "CONFLICT (content): hypothetical merge\n"
            falsePrefixStart = B.replicate (4096 - B.length reason - 10) 122 <> "\nCONFLICTING prefix text\n"
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/force-status\" ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  echo 'fatal: status competition' >&2; exit 64; fi" ]
        forM_ [False, True] $ \debug -> withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          writeFile forceStatus ""
          forM_ ["stdout", "stderr"] $ \source -> forM_ [False, True] $ \genuine -> do
            let prefix = reason <> "\n" <> falsePrefixStart <> B.replicate 15000 122
                payload = prefix <> (if genuine then "\n" else " ") <> tailCue <> B.replicate (8192 - B.length tailCue) 113
                diagnosis = if genuine then "CONFLICT (content)" else "unable to open settings"
            B.writeFile (root </> "cue-output") payload
            assertBool "the cue starts at the retained tail" (tailCue `B.isPrefixOf` B.takeEnd 8192 payload)
            forgetCalls sandbox
            manualByMenu terminal ("cat \"$GIT_CEILING_DIRECTORIES/cue-output\"" <>
              (if source == "stderr" then " >&2" else "") <> "; exit 31")
            settled terminal ["alpha | Manual | err", diagnosis, "alpha | Status | err", "status competition"]
            frame <- screen terminal
            assertBool (C.unpack frame) (screenLineCount 80 frame <= 13 && any
              (\row -> all (`B.isInfixOf` row) ["alpha | Manual | err", diagnosis]) (C.lines frame))
            when (not genuine) (assertBool (C.unpack frame) (not ("CONFLICT" `B.isInfixOf` frame)))
            refreshes sandbox >>= (@?= [repoPath repo])
            readDetails terminal [source <> " | " <> reason, source <> " | " <> B.init tailCue, "output truncated"]
            send terminal "d" >> menu terminal
          removeFile forceStatus
  , testCase "a sampled long operand keeps the real command error at the end of the line" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let operand = B.intercalate "/" [B.replicate 195 byte | byte <- [97, 98, 99]]
            cause = "No such file or directory"
            script = C.unwords
              [ "root=$GIT_CEILING_DIRECTORIES; flood() { head -c 19000 /dev/zero | tr '\\000' '.'; printf '\\n'; };"
              , "flood; code=0; cat '" <> operand <> "' 2> \"$root/why\" || code=$?;"
              , "cat \"$root/why\"; printf '%s' \"$code\" > \"$root/code\"; flood; exit \"$code\"" ]
        forM_ [False, True] $ \debug -> withProductWindow 50 160 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          forM_ ["stdout", "stderr"] $ \source -> do
            forgetCalls sandbox
            manualByMenu terminal ("{ " <> script <> "; }" <> if source == "stderr" then " >&2" else "")
            settled terminal ["alpha | Manual | err", cause]
            checkRow terminal "alpha" "err"
            ready <- screen terminal
            assertBool (C.unpack ready) (screenLineCount 160 ready <= 50 && any
              (\row -> all (`B.isInfixOf` row) ["alpha | Manual | err", cause]) (C.lines ready))
            actual <- B.readFile (sandboxRoot sandbox </> "why")
            let (beforeCause, fromCause) = B.breakSubstring cause actual
            assertBool (C.unpack actual) (B.length beforeCause > 512 && not (B.null fromCause))
            B.readFile (sandboxRoot sandbox </> "code") >>= (@?= "1")
            refreshes sandbox >>= (@?= [repoPath repo])
            readDetails terminal [source <> " | cat: ", "[line middle omitted]", cause, "output truncated"]
            send terminal "d" >> menu terminal
  , testCase "successful pull and switch, failed dash operand and shell-looking operand" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "branches"
        advanceRemote sandbox repo "pull-target\n"
        let path = repoPath repo
        _ <- fixtureGit sandbox path ["branch", "topic"]
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          act terminal "p"
          settled terminal ["branches | Pull"]
          B.readFile (path </> "a") >>= (@?= "pull-target\n")
          switchByMenu terminal "topic"
          fixtureGit sandbox path ["branch", "--show-current"] >>= (@?= "topic")
          checkRow terminal "branches" "topic"
          before <- snapshot sandbox path
          forM_ ["-Cmain", "main && touch marker"] $ \input -> do
            switchByMenu terminal input
            settled terminal ["branches | Switch | err", input]
            snapshot sandbox path >>= assertUnchanged "the worktree, index, local and remote refs" before
  , testCase "startup, explicit and follow-up status failures are independent of action results" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "statusy"
        let path = repoPath repo
            failStatus = sandboxRoot sandbox </> "status-failure"
        installGitWrapper sandbox
          [ "if [ -f \"$root/status-failure\" ] && [ \"$1\" = status ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "printf 'fatal: status injection witness\\n' >&2; exit 78; fi" ]
        writeFile failStatus ""
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          settled terminal ["statusy | Status | err", "status injection witness"]
          refreshes sandbox >>= (@?= [path])
          send terminal "u" >> menu terminal
          settled terminal ["statusy | Status | err", "status injection witness"]
          manualByMenu terminal "printf 'action succeeded witness\\n'"
          settled terminal ["statusy | Status | err", "status injection witness", "Manual #1", "1 succeeded"]
          journalOnly terminal ["action succeeded witness"] [] ["stdout | action succeeded witness"]
          manualByMenu terminal "echo action stdout; echo action stderr >&2; exit 43"
          settled terminal ["statusy | Status | err", "status injection witness", "statusy | Manual | err"
            , "action stdout", "action stderr", "Exited with status 43"]
          readDetails terminal ["stdout | action stdout", "stderr | action stderr", "Exited with status 43"]
          send terminal "d" >> menu terminal
          removeFile failStatus
          send terminal "u" >> menu terminal
          settled terminal ["statusy | Manual | err", "action stderr"]
          frame <- screen terminal
          assertBool (C.unpack frame) (not ("status injection witness" `B.isInfixOf` frame))
          checkRow terminal "statusy" "main"
          manualByMenu terminal "exit 17"
          settled terminal ["statusy | Manual | err", "Exited with status 17"]
          manualByMenu terminal "git commit -m empty"
          settled terminal ["statusy | Manual | err", "nothing to commit"]
          readDetails terminal ["stdout | nothing to commit"]
  , testCase "failed status queries display genuine diagnostics without their raw machine records" $
      forM_ [False, True] $ \debug -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            root = sandboxRoot sandbox
            flag = root </> "fault-command"
            channelFlag = root </> "diagnostic-source"
            tag = "raw-tag-proof"
            releaseHeld = do
              writeFile (root </> "release-status") ""
              started <- doesFileExist (root </> "status-holder-started")
              when started (void (eventually "status holder to retire" (appeared (root </> "status-holder-done"))))
        installGitWrapper sandbox
          [ "if [ -f \"$root/fault-command\" ] && [ \"$1\" = \"$(cat \"$root/fault-command\")\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  case $(cat \"$root/diagnostic-source\") in"
          , "    stdout) echo 'fatal: status stdout witness' ;;"
          , "    stderr) echo 'fatal: status stderr witness' >&2 ;;"
          , "    both) echo 'fatal: status stdout witness'; echo 'warning: status stderr witness' >&2 ;;"
          , "    eof) printf 'fatal: status stdout witness' ;;"
          , "    hold) echo 'fatal: status stdout witness'; ("
            ++ " : > \"$root/status-holder-started\"; n=0; while [ ! -f \"$root/release-status\" ]"
            ++ " && [ \"$n\" -lt 240 ]; do n=$((n+1)); sleep 0.02; done; : > \"$root/status-holder-done\""
            ++ " ) 2>/dev/null & ;; esac"
          , "  exit 89; fi" ]
        withProductWindow 40 120 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          checkRow terminal "queried" "main"
          _ <- fixtureGit sandbox path ["tag", "-am", "exact tag witness", tag]
          _ <- fixtureGit sandbox path ["switch", "--detach"]
          write path "a" "modified while status is unavailable\n"
          forM_ ["status", "tag", "describe" :: String] $ \query ->
            forM_ ["stdout", "stderr", "both", "eof", "hold" :: String] $ \source -> do
              let heading = if query == "status" then "queried | Status | err" else "queried | Status exact tag | err"
                  reasons = ["stdout | fatal: status stdout witness" | source /= "stderr"]
                         ++ ["status stderr witness" | source == "stderr" || source == "both"]
                         ++ ["stdout | capture incomplete: pipe still open after exit" | source == "hold"]
              when (source == "hold") $ forM_ ["release-status", "status-holder-started", "status-holder-done"] $ \name -> do
                let marker = root </> name
                exists <- doesFileExist marker
                when exists (removeFile marker)
              writeFile flag query
              writeFile channelFlag source
              forgetCalls sandbox
              let verify = do
                    send terminal "u" >> menu terminal
                    settled terminal (heading : reasons)
                    when (source == "hold") $ do
                      doesFileExist (root </> "status-holder-started") >>= (@?= True)
                      doesFileExist (root </> "status-holder-done") >>= (@?= False)
                    rowOf terminal "queried" >>= (@?= ["queried", "main", "stale", "err"])
                    readDetails terminal (heading : "Exited with status 89" : reasons)
                    raw <- transcript terminal
                    assertBool "machine output reached the terminal" $ not (any (`B.isInfixOf` raw) ["# branch.oid", "# branch.head", C.pack tag])
                    calls <- recordedCalls sandbox
                    length [() | Call dir (op : _) <- calls, dir == path, op == C.pack query] @?= 1
                    send terminal "d" >> menu terminal
              if source == "hold"
                then (verify `onException` void (try releaseHeld :: IO (Either SomeException ()))) >> releaseHeld
                else verify
          removeFile flag
          send terminal "u" >> menu terminal
          checkRow terminal "queried" (C.pack tag)
          checkRow terminal "queried" "1"
          recovered <- screen terminal
          assertBool (C.unpack recovered) (not ("queried | Status" `B.isInfixOf` recovered))
  , testCase "failed machine environment inventory shows its diagnostic without raw variable names" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            flag = sandboxRoot sandbox </> "failure-inventory"
        write path "a" "modified\n"
        installGitWrapper sandbox
          [ "if [ \"$1 $2\" = 'rev-parse --local-env-vars' ] && [ -f \"$root/failure-inventory\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  printf 'fatal: synthetic environment inventory failure'; exit 89; fi" ]
        before <- snapshot sandbox path
        withProductWindow 40 120 sandbox [] $ \terminal -> do
          menu terminal
          writeFile flag ""
          forgetCalls sandbox
          promptBy terminal [("a", "(C)ommit"), ("c", "Message:")]
          send terminal "inventory failed\r" >> menu terminal
          settled terminal ["Git cannot be used.\nRepoConductor did not stage, commit or push.", "fatal: synthetic environment inventory failure"]
          raw <- transcript terminal
          assertBool "raw Git environment names reached the terminal" (not ("GIT_INDEX_FILE" `B.isInfixOf` raw))
          snapshot sandbox path >>= assertUnchanged "index, worktree and refs" before
          calls <- recordedCalls sandbox
          length [() | Call _ ["rev-parse", "--local-env-vars"] <- calls] @?= 1
          publishWrites calls @?= []
          removeFile flag
          _ <- ask terminal "clean preview"
          send terminal "x" >> menu terminal
  , testCase "malformed successful status replies keep stderr without displaying raw facts" $
      forM_ [False, True] $ \debug -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            flag = sandboxRoot sandbox </> "invalid-fact"
        installGitWrapper sandbox
          [ "if [ -f \"$root/invalid-fact\" ] && [ \"$1\" = \"$(cat \"$root/invalid-fact\")\" ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  case $1 in"
          , "    status) printf '# branch.oid raw-invalid-oid\\n# branch.head raw-invalid-branch\\n'; echo 'error: unable to open the index' >&2 ;;"
          , "    describe) printf 'raw-invalid-tag\\nraw-second-tag\\n'; echo 'error: unable to inspect the exact tag' >&2 ;; esac"
          , "  exit 0; fi" ]
        withProductWindow 40 120 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          _ <- fixtureGit sandbox path ["tag", "-am", "exact tag witness", "exact"]
          _ <- fixtureGit sandbox path ["switch", "--detach"]
          write path "a" "modified while facts are invalid\n"
          forM_ [("status", "Git returned incomplete or invalid branch status", "unable to open the index"),
            ("describe", "Git did not name the exact tag", "unable to inspect the exact tag")] $ \(query, problem, reason) -> do
              writeFile flag (C.unpack query)
              forgetCalls sandbox
              send terminal "u" >> menu terminal
              let heading = if query == "status" then "queried | Status | err" else "queried | Status exact tag | err"
              settled terminal [heading, problem, "stderr | error: " <> reason, "(D)etails"]
              rowOf terminal "queried" >>= (@?= ["queried", "main", "stale", "err"])
              readDetails terminal [heading, problem, "stderr | error: " <> reason]
              raw <- transcript terminal
              assertBool "invalid machine output reached the terminal" $ not ("raw-invalid-" `B.isInfixOf` raw || "raw-second-tag" `B.isInfixOf` raw)
              calls <- recordedCalls sandbox
              length [() | Call dir (op : _) <- calls, dir == path, op == query] @?= 1
              send terminal "d" >> menu terminal
          removeFile flag
          send terminal "u" >> menu terminal
          checkRow terminal "queried" "exact"
          checkRow terminal "queried" "1"
  , testCase "unfinished dashboard porcelain cannot replace settled status facts" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            flag = sandboxRoot sandbox </> "cut-status"
            heading = "queried | Status | err"
            reasons = [heading, "git status: incomplete records", "stderr | error: status reply was cut"]
            row terminal expected = screen terminal >>= numberedRows >>= (@?= ["1" : expected])
        write path "a" "modified\n"
        write path "new" "untracked\n"
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/cut-status\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" > \"$root/whole-status\" || exit \"$?\""
          , "  grep '^# ' \"$root/whole-status\" || exit \"$?\""
          , "  printf 'fatal: RAW-UNFINISHED-STATUS'; echo 'error: status reply was cut' >&2; exit 0; fi" ]
        writeFile flag ""
        withProductWindow 40 120 sandbox [] $ \terminal -> do
          menu terminal
          settled terminal reasons
          row terminal ["queried", "failed", "?", "?", "?", "err"]
          refreshes sandbox >>= (@?= [path])
          removeFile flag
          send terminal "u" >> menu terminal
          row terminal ["queried", "main", "changed", "2"]
          write path "newer" "another untracked file\n"
          writeFile flag ""
          forgetCalls sandbox
          send terminal "u" >> menu terminal
          settled terminal reasons
          row terminal ["queried", "main", "stale,", "changed", "2", "err"]
          refreshes sandbox >>= (@?= [path])
          forgetCalls sandbox
          manualByMenu terminal "echo successful action witness"
          settled terminal ("Manual #1" : "1 succeeded" : reasons)
          journalOnly terminal ["successful action witness"] reasons ["stdout | successful action witness"]
          row terminal ["queried", "main", "stale,", "changed", "2", "err"]
          refreshes sandbox >>= (@?= [path])
          raw <- transcript terminal
          assertBool "the rejected status payload must stay hidden" (not ("RAW-UNFINISHED-STATUS" `B.isInfixOf` raw))
          removeFile flag
          send terminal "u" >> menu terminal
          row terminal ["queried", "main", "changed", "3"]
          recovered <- screen terminal
          assertBool (C.unpack recovered) (not (heading `B.isInfixOf` recovered))
  , testCase "complete large porcelain and exact detached tag selection with query failure and recovery" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "detached"
        let path = repoPath repo
            failTag = sandboxRoot sandbox </> "fail-tag-lookup"
        installGitWrapper sandbox
          [ "if [ \"$1\" = describe ] && [ -f \"$root/fail-tag-lookup\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "printf 'fatal: tag probe failed witness\\n' >&2; exit 128; fi" ]
        _ <- fixtureGit sandbox path ["switch", "--detach"]
        forM_ [1 .. 180 :: Int] $ \n -> write path (show n ++ replicate 120 'x') ""
        porcelain <- fixtureGit sandbox path ["status", "--porcelain=v2", "--branch"]
        assertBool "status exceeds diagnostic capacity" (B.length porcelain > 15360)
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          checkRow terminal "detached" "HEAD"
          checkRow terminal "detached" "180"
          _ <- fixtureGit sandbox path ["tag", "first"]
          send terminal "u" >> menu terminal
          checkRow terminal "detached" "first"
          _ <- fixtureGit sandbox path ["tag", "-am", "release marker", "release"]
          choice <- fixtureGit sandbox path ["describe", "--tags", "--exact-match", "HEAD"]
          choice @?= "release"
          send terminal "u" >> menu terminal
          checkRow terminal "detached" choice
          forgetCalls sandbox
          writeFile failTag ""
          send terminal "u" >> menu terminal
          settled terminal ["detached | Status exact tag | err", "tag probe failed witness"]
          checkRow terminal "detached" "release"
          checkRow terminal "detached" "err"
          refreshes sandbox >>= (@?= [path])
          calls <- recordedCalls sandbox
          assertBool (show calls) (any (\(Call _ args) -> "describe" `elem` args) calls)
          removeFile failTag
          send terminal "u" >> menu terminal
          checkRow terminal "detached" "release"
          frame <- screen terminal
          assertBool (C.unpack frame) (not ("tag probe failed witness" `B.isInfixOf` frame))
          _ <- fixtureGit sandbox path ["-c", "advice.nestedTag=false", "tag", "-am", "outer marker", "outer", "release"]
          _ <- fixtureGit sandbox path ["tag", "-d", "release", "first"]
          fixtureGit sandbox path ["tag", "--points-at", "HEAD"] >>= (@?= "outer")
          fixtureGit sandbox path ["describe", "--tags", "--exact-match", "HEAD"] >>= (@?= "outer")
          send terminal "u" >> menu terminal
          checkRow terminal "detached" "outer"
          manualByMenu terminal "true"
          checkRow terminal "detached" "outer"
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          checkRow terminal "detached" "outer"
          _ <- fixtureGit sandbox path ["config", "core.abbrev", "4"]
          _ <- fixtureGit sandbox path ["config", "column.tag", "always"]
          _ <- fixtureGit sandbox path ["update-ref", "refs/tags/nested-alias", "refs/tags/outer"]
          _ <- fixtureGit sandbox path ["tag", "-d", "outer"]
          _ <- fixtureGit sandbox path ["tag", "first"]
          alias <- fixtureGit sandbox path ["describe", "--tags", "--exact-match", "HEAD"]
          assertBool (show alias) ("outer-0-g" `B.isPrefixOf` alias)
          listing <- fixtureGit sandbox path ["tag", "--points-at", "HEAD"]
          assertBool (show listing) ("first " `B.isPrefixOf` listing && "nested-alias" `B.isInfixOf` listing)
          send terminal "u" >> menu terminal
          checkRow terminal "detached" alias
  , testCase "detached tag status accepts only usable exact replies across refresh paths" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            flag = sandboxRoot sandbox </> "tag-fault"
            heading = "queried | Status exact tag | err"
            badName = "Git did not name the exact tag"
            witness = "error: exact tag inspection failed"
            absentReason = "Git returned an empty exact-tag list with stderr output"
            row terminal expected = screen terminal >>= numberedRows >>= (@?= ["1" : expected])
            checkedCalls operations = do
              refreshes sandbox >>= (@?= [path])
              calls <- recordedCalls sandbox
              sort [op | Call dir (op : _) <- calls, dir == path, op `elem` ["tag", "describe"]] @?= operations
        _ <- fixtureGit sandbox path ["tag", "-am", "real tag fixture", "release-test"]
        _ <- fixtureGit sandbox path ["switch", "--detach"]
        write path "a" "modified\n"
        write path "new" "untracked\n"
        installGitWrapper sandbox
          [ "if [ -f \"$root/tag-fault\" ]; then"
          , "  case \"$1:$(cat \"$root/tag-fault\")\" in"
          , "    describe:prior|describe:invalid|tag:empty)"
          , "      printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\";;"
          , "    *) exec \"$root/bin/git-recorder\" \"$@\";; esac"
          , "  case $(cat \"$root/tag-fault\") in"
          , "    prior) echo 'fatal: prior describe failure' >&2; exit 78;;"
          , "    invalid) echo 'fatal: raw invalid tag payload'; echo 'error: exact tag inspection failed' >&2; exit 0;;"
          , "    empty) echo 'error: exact tag inventory failed' >&2; exit 0;; esac; fi" ]
        forgetCalls sandbox
        writeFile flag "invalid"
        withProductWindow 40 120 sandbox [] $ \terminal -> do
          menu terminal
          settled terminal [heading, badName, witness]
          row terminal ["queried", "failed", "?", "?", "?", "err"]
          checkedCalls ["describe", "tag"]
          removeFile flag
          send terminal "u" >> menu terminal
          row terminal ["queried", "release-test", "at", "tag", "-", "-", "2"]
          write path "newer" "more untracked\n"
          writeFile flag "prior"
          send terminal "u" >> menu terminal
          settled terminal [heading, "fatal: prior describe failure"]
          row terminal ["queried", "release-test", "stale,", "at", "tag", "-", "-", "2", "err"]
          writeFile flag "invalid"
          forgetCalls sandbox
          send terminal "u" >> menu terminal
          settled terminal [heading, badName, "stderr | " <> witness]
          row terminal ["queried", "release-test", "stale,", "at", "tag", "-", "-", "2", "err"]
          checkedCalls ["describe", "tag"]
          forgetCalls sandbox
          manualByMenu terminal "echo exact-tag action witness"
          settled terminal [heading, badName, witness, "Manual #1", "1 succeeded"]
          journalOnly terminal ["exact-tag action witness"] [heading, badName, witness] ["stdout | exact-tag action witness"]
          row terminal ["queried", "release-test", "stale,", "at", "tag", "-", "-", "2", "err"]
          checkedCalls ["describe", "tag"]
          writeFile flag "empty"
          forgetCalls sandbox
          send terminal "u" >> menu terminal
          settled terminal [heading, absentReason, "error: exact tag inventory failed"]
          row terminal ["queried", "release-test", "stale,", "at", "tag", "-", "-", "2", "err"]
          checkedCalls ["tag"]
          raw <- transcript terminal
          assertBool "the rejected tag reply must stay hidden" (not ("raw invalid tag payload" `B.isInfixOf` raw))
          removeFile flag
          send terminal "u" >> menu terminal
          row terminal ["queried", "release-test", "at", "tag", "-", "-", "3"]
          _ <- fixtureGit sandbox path ["tag", "-d", "release-test"]
          forgetCalls sandbox
          send terminal "u" >> menu terminal
          row terminal ["queried", "HEAD", "detached", "-", "-", "3"]
          checkedCalls ["tag"]
  , testCase "failed exact-tag listing keeps tag names separate from real diagnostics" $
      forM_ [False, True] $ \debug -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "listed"
        let path = repoPath repo
            flag = sandboxRoot sandbox </> "tag-listing-fault"
            heading = "listed | Status exact tag | err"
            stderrReason = "stderr | fatal: tag enumeration interrupted"
            stdoutReason = "stdout | cat: ./absent-exact-tag-inventory: No such file or directory"
            withoutRecords frame = assertBool (C.unpack frame)
              (not (any (`B.isInfixOf` frame) ["connection", "refused"]))
        _ <- fixtureGit sandbox path ["switch", "--detach"]
        _ <- fixtureGit sandbox path ["config", "column.tag", "always"]
        _ <- fixtureGit sandbox path ["config", "color.ui", if debug then "always" else "never"]
        oid <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        let tagCall = ["tag", "--no-column", "--points-at", oid]
            describeCall = ["describe", "--tags", "--exact-match", oid]
            checkLookups expected = do
              refreshes sandbox >>= (@?= [path])
              calls <- recordedCalls sandbox
              sort [args | Call dir args@(name : _) <- calls, dir == path,
                name `elem` ["tag", "describe"]] @?= sort expected
        installGitWrapper sandbox
          [ "if [ \"$1\" = tag ] && [ -f \"$root/tag-listing-fault\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" > \"$root/forwarded-tag-list\" || exit \"$?\""
          , "  cat \"$root/forwarded-tag-list\""
          , "  if [ \"$(cat \"$root/tag-listing-fault\")\" = stdout ]; then cat ./absent-exact-tag-inventory 2>&1; fi"
          , "  echo 'fatal: tag enumeration interrupted' >&2; exit 73; fi" ]
        withProductWindow 40 120 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          rowOf terminal "listed" >>= (@?= ["listed", "HEAD", "detached", "-", "-"])
          _ <- fixtureGit sandbox path ["tag", "connection"]
          _ <- fixtureGit sandbox path ["tag", "-am", "annotated enumeration fixture", "refused"]
          let pointArgs = ["tag", "--points-at", C.unpack oid]
          columns <- fixtureGit sandbox path pointArgs
          (map C.words (C.lines columns)) @?= [["connection", "refused"]]
          chosen <- fixtureGit sandbox path ["describe", "--tags", "--exact-match", C.unpack oid]
          chosen @?= "refused"
          write path "a" "modified while tag enumeration fails\n"
          forM_ ["stderr", "stdout"] $ \fault -> do
            writeFile flag fault
            forgetCalls sandbox
            send terminal "u" >> menu terminal
            let reasons = [heading, "Exited with status 73", stderrReason] ++ [stdoutReason | fault == "stdout"]
            settled terminal reasons
            rowOf terminal "listed" >>= (@?= ["listed", "HEAD", "stale,", "detached", "-", "-", "err"])
            screen terminal >>= withoutRecords
            details <- B.intercalate "\n" <$> linesOfDetails terminal
            assertBool (C.unpack details) (all (`B.isInfixOf` details) reasons)
            withoutRecords details
            send terminal "d" >> menu terminal
            B.readFile (sandboxRoot sandbox </> "forwarded-tag-list") >>= (@?= "connection\nrefused\n")
            checkLookups [tagCall]
          removeFile flag
          forgetCalls sandbox
          send terminal "u" >> menu terminal
          checkRow terminal "listed" chosen
          checkRow terminal "listed" "1"
          checkLookups [tagCall, describeCall]
          recovered <- screen terminal
          assertBool (C.unpack recovered) (not (heading `B.isInfixOf` recovered))
  , testCase "failed exact-tag queries keep high-byte tag names out of diagnostics" $
      forM_ [False, True] $ \debug ->
        forM_ ["files", "reftable"] $ \backend -> withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "queried"
          let path = repoPath repo
              root = sandboxRoot sandbox
              flag = root </> "tag-byte-fault"
              heading = "queried | Status exact tag | err"
              stderrReason = "stderr | fatal: independent tag inspection failure"
              stdoutReason = "stdout | cat: ./absent-tag-byte-operand: No such file or directory"
              bytes = if backend == "reftable" then B.singleton 160 else B.pack [215, 160]
              tag = "connection" <> bytes <> "refused"
              rendered = if backend == "reftable" then ["\"connection\\xa0refused\""]
                else [tag, "\"connection\\u{5e0}refused\""]
              withoutName frame = assertBool (C.unpack frame)
                (not (any (`B.isInfixOf` frame) ["connection", "refused"]))
          when (backend == "reftable") $
            void (fixtureGit sandbox path ["refs", "migrate", "--ref-format=reftable"])
          fixtureGit sandbox path ["rev-parse", "--show-ref-format"] >>= (@?= C.pack backend)
          _ <- fixtureGit sandbox path ["switch", "--detach"]
          oid <- fixtureGit sandbox path ["rev-parse", "HEAD"]
          let tagCall = ["tag", "--no-column", "--points-at", oid]
              describeCall = ["describe", "--tags", "--exact-match", oid]
              checkLookups expected = do
                refreshes sandbox >>= (@?= [path])
                calls <- recordedCalls sandbox
                sort [args | Call dir args@(name : _) <- calls, dir == path,
                  name `elem` ["tag", "describe"]] @?= sort expected
          installGitWrapper sandbox
            [ "if [ -f \"$root/tag-byte-fault\" ] && [ \"$1\" = \"$(cat \"$root/tag-byte-fault\")\" ]; then"
            , "  \"$root/bin/git-recorder\" \"$@\" > \"$root/forwarded-tag-bytes\" || exit \"$?\""
            , "  cat \"$root/forwarded-tag-bytes\"; cat ./absent-tag-byte-operand 2>&1"
            , "  echo 'fatal: independent tag inspection failure' >&2; exit 73; fi" ]
          withProductWindow 40 120 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            rowOf terminal "queried" >>= (@?= ["queried", "HEAD", "detached", "-", "-"])
            _ <- fixtureGitInput sandbox path ["update-ref", "--stdin", "-z"] ("create refs/tags/" <> tag <> "\0" <> oid <> "\0")
            fixtureGit sandbox path (map C.unpack tagCall) >>= (@?= tag)
            fixtureGit sandbox path (map C.unpack describeCall) >>= (@?= tag)
            write path "a" "modified while tag inspection fails\n"
            forM_ [("tag", [tagCall]), ("describe", [tagCall, describeCall])] $ \(fault, expected) -> do
              writeFile flag fault
              forgetCalls sandbox
              send terminal "u" >> menu terminal
              let reasons = [heading, "Exited with status 73", stderrReason, stdoutReason]
              settled terminal reasons
              rowOf terminal "queried" >>= (@?= ["queried", "HEAD", "stale,", "detached", "-", "-", "err"])
              screen terminal >>= withoutName
              details <- B.intercalate "\n" <$> linesOfDetails terminal
              assertBool (C.unpack details) (all (`B.isInfixOf` details) reasons)
              withoutName details
              send terminal "d" >> menu terminal
              B.readFile (root </> "forwarded-tag-bytes") >>= (@?= tag <> "\n")
              checkLookups expected
            removeFile flag
            forgetCalls sandbox
            send terminal "u" >> menu terminal
            checkRow terminal "queried" "1"
            checkLookups [tagCall, describeCall]
            recovered <- screen terminal
            assertBool (C.unpack recovered) (not (heading `B.isInfixOf` recovered))
            details <- linesOfDetails terminal
            assertBool (show details) (any (\name -> ("  Branch " <> name) `elem` details) rendered)
  , testCase "a non-Git script refreshes frozen targets, and tags and empty selection do not" $
      withSandbox $ \sandbox -> do
        one <- newRepo sandbox "target-one"
        two <- newRepo sandbox "target-two"
        forM_ [one, two] $ \repo -> do
          let path = repoPath repo
          writeProgram (path </> "sync.sh") ["#!/bin/sh", "printf 'sync ran\\n'; git switch -c moved; echo dirty > a; exit 11"]
          commitAll sandbox path "script"
        withProduct sandbox ["--no-startup-refresh"] $ \terminal -> do
          menu terminal
          refreshes sandbox >>= (@?= [])
          send terminal "u" >> menu terminal
          refreshes sandbox >>= (@?= sort (map repoPath [one, two]))
          filterBy terminal "n" "target-one"
          filterBy terminal "b" "main"
          forgetCalls sandbox
          manualByMenu terminal "./sync.sh"
          settled terminal ["target-one | Manual | err", "sync ran", "Exited with status 11"]
          readDetails terminal ["target-one | Manual | err", "stdout | sync ran", "Exited with status 11"]
          send terminal "d" >> menu terminal
          refreshes sandbox >>= (@?= [repoPath one])
          fixtureGit sandbox (repoPath one) ["branch", "--show-current"] >>= (@?= "moved")
          fixtureGit sandbox (repoPath two) ["branch", "--show-current"] >>= (@?= "main")
          forgetCalls sandbox
          act terminal "f"
          refreshes sandbox >>= (@?= [])
          send terminal "f" >> waitFor terminal "(N)ame" >> waitKeyRead terminal
          send terminal "a" >> menu terminal
          addDashboardTag terminal "github"
          refreshes sandbox >>= (@?= [])
          checkRow terminal "target-one" "github"
          settled terminal ["target-one | Manual | err"]
  , testCase "lazygit uses the terminal in order, restores modes and reports exit and launch failures" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha-one"
        _ <- newRepo sandbox "beta-two"
        let standIn = sandboxRoot sandbox </> "bin" </> "lazygit"
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          act terminal "l"
          settled terminal ["alpha-one | lazygit | err", "beta-two | lazygit | err", "Could not start"]
          writeProgram standIn
            [ "#!/bin/sh", "test -t 0 && test -t 1 && test -t 2 || exit 49"
            , "printf 'lazygit fixture %s\\n' \"${PWD##*/}\""
            , "IFS= read -r answer; test \"$answer\" = quit || exit 48"
            , "stty -icanon -echo"
            , "case $PWD in *alpha-one) exit 0;; *) exit 47;; esac" ]
          send terminal "a" >> waitFor terminal "(L)azygit" >> waitKeyRead terminal
          send terminal "l" >> waitFor terminal "lazygit fixture alpha-one" >> waitLineRead terminal
          send terminal "quit\r" >> waitFor terminal "lazygit fixture beta-two" >> waitLineRead terminal
          send terminal "quit\r"
          menu terminal
          settled terminal ["alpha-one | lazygit", "beta-two | lazygit | err", "Exited with status 47"]
          writeProgram standIn ["#!/path/that/does/not/exist"]
          act terminal "l"
          settled terminal ["alpha-one | lazygit | err", "Could not start"]
          send terminal "q"
          waitFor terminal "Thank you for using RepoConductor."
  , testCase "concurrent Manual channels stay with identical basenames" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "left/project"
        _ <- newRepo sandbox "right/project"
        withProduct sandbox ["--jobs", "2"] $ \terminal -> do
          menu terminal
          manualByMenu terminal $ C.intercalate " "
            [ "case $PWD in */left/*) printf 'left stdout\\n'; printf 'left stderr\\n' >&2;;"
            , "*) printf 'right stdout\\n'; printf 'right stderr\\n' >&2; exit 29;; esac" ]
          settled terminal ["Manual #1", "1 succeeded", "1 problem", "[#2] project | Manual | err", "right stderr"]
          frame <- screen terminal
          table <- numberedRows frame
          sort (map (take 2) table) @?= [["1", "project"], ["2", "project"]]
          details <- B.concat <$> linesOfDetails terminal
          forM_ [frame, details] $ \view ->
            assertBool (C.unpack view) (not (any (`B.isInfixOf` view) ["left stdout", "left stderr"]))
          assertBool (C.unpack details) (all (`B.isInfixOf` details)
            ["[#2] right/project | Manual | err", "stdout | right stdout", "stderr | right stderr", "Exited with status 29"])
          journal <- B.concat <$> newestJournal terminal
          let (left, right) = B.breakSubstring "[#2]" (snd (B.breakSubstring "[#1]" journal))
              own side = ["stdout | " <> side <> " stdout", "stderr | " <> side <> " stderr"]
              fullPath side = C.pack (scanRoot sandbox </> C.unpack side </> "project")
          forM_ [(left, "left", "right"), (right, "right", "left")] $ \(section, here, other) ->
            assertBool (C.unpack journal) (all (`B.isInfixOf` section) (fullPath here : own here)
              && not (any (`B.isInfixOf` section) (fullPath other : own other)))
          assertBool (C.unpack journal) ("Exited successfully (status 0)" `B.isInfixOf` left)
          assertBool (C.unpack journal) ("Exited with status 29" `B.isInfixOf` right)
          refreshes sandbox >>= (@?= sort [scanRoot sandbox </> "left/project", scanRoot sandbox </> "right/project"
            , scanRoot sandbox </> "left/project", scanRoot sandbox </> "right/project"])
  , testCase "Manual reaches a fresh menu with EOF, no tty, and a live pipe holder" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "held-manual"
        let path = repoPath repo
        write path "hold" (C.unlines
          [ "if IFS= read -r line; then exit 39; fi"
          , "if ( : < /dev/tty ) 2>/dev/null; then exit 38; fi"
          , "(n=0; while [ ! -f release ] && [ \"$n\" -lt 400 ]; do n=$((n+1)); sleep 0.02; done; : > retired) &"
          , "echo $! > holder.pid"
          , "echo EOF-and-no-tty; echo descriptor-held-witness >&2"
          ])
        withProduct sandbox [] $ \terminal -> do
          let releaseHeld = do
                write path "release" ""
                recorded <- doesFileExist (path </> "holder.pid")
                when recorded $ void $ eventually "Manual fixture holder to retire" (appeared (path </> "retired"))
          menu terminal
          (do
            manualByMenu terminal "sh hold"
            settled terminal ["held-manual | Manual | warn", "Succeeded (capture incomplete)"]
            pid <- read <$> readFile (path </> "holder.pid")
            signalProcess nullSignal pid
            doesFileExist (path </> "retired") >>= (@?= False)
            send terminal "a"
            waitFor terminal "(M)anual"
            waitKeyRead terminal
            send terminal "x" >> menu terminal
            journalOnly terminal ["EOF-and-no-tty", "descriptor-held-witness"]
              ["Exited successfully (capture incomplete)", "capture incomplete: pipe still open after exit"]
              ["stdout | EOF-and-no-tty", "stderr | descriptor-held-witness", "capture incomplete: pipe still open after exit"]
            ) `onException` void (try releaseHeld :: IO (Either SomeException ()))
          releaseHeld
  , testCase "Debug and Details retain repeated stream lines in order" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "repeated"
        forM_ [False, True] $ \debug -> withSizedProduct sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          manualByMenu terminal "printf 'again\\nmiddle\\nagain\\n'; printf 'error: repeated\\nother\\nerror: repeated\\n' >&2; exit 2"
          let inOrder =
                [ "  stdout | again\n  stdout | middle\n  stdout | again"
                , "  stderr | error: repeated\n  stderr | other\n  stderr | error: repeated" ]
          frame <- screen terminal
          assertBool (C.unpack frame) (not (any (`B.isInfixOf` frame) inOrder))
          readDetails terminal inOrder
          journal <- newestJournal terminal
          let streams = [line | raw <- journal, let line = C.dropWhile (== ' ') raw
                              , any (`B.isPrefixOf` line) ["stdout | ", "stderr | "]]
          streams @?= ["stdout | again", "stdout | middle", "stdout | again",
                      "stderr | error: repeated", "stderr | other", "stderr | error: repeated"]
  , testCase "all selected rows are inspectable in a finite dashboard and paging changes no scope" $
      withSandbox $ \sandbox -> do
        repos <- mapM (newRepo sandbox . ("scope-" ++) . show) [10 .. 29 :: Int]
        let lastRepo = last repos
        write (repoPath lastRepo) "a" "its change\n"
        withSizedProduct sandbox [] $ \terminal -> do
          menu terminal
          settled terminal ["of 20 selected repositories", "(D)etails"]
          visible <- linesOfDetails terminal
          let listing = takeWhile (/= "Repository paths") (drop 1 (dropWhile (/= "Repositories") visible))
              rows = [fields | entry <- listing, let fields = C.words entry, (_:name:_) <- [fields], "scope-" `B.isPrefixOf` name]
          map (take 2) rows @?= [[C.pack (show n), "scope-" <> C.pack (show (n + 9))] | n <- [1 .. 20 :: Int]]
          assertBool (show visible) (any (\row -> take 2 row == ["20", "scope-29"] && "1" `elem` drop 2 row) rows)
          send terminal "d" >> menu terminal
          filterBy terminal "n" "!scope-10"
          forgetCalls sandbox
          manualByMenu terminal "echo action > selected"
          refreshes sandbox >>= (@?= sort (map repoPath (drop 1 repos)))
          mapM (doesFileExist . (</> "selected") . repoPath) repos >>= (@?= False : replicate 19 True)
  , testCase "a fresh cause on either stream outranks old failures and a long noise line" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha-old"
        _ <- newRepo sandbox "zeta-fresh"
        withSizedProduct sandbox [] $ \terminal -> do
          menu terminal
          filterBy terminal "n" "alpha-old"
          manualByMenu terminal "echo older-error >&2; exit 7"
          clearFilters terminal
          filterBy terminal "n" "zeta-fresh"
          forM_ [(" >&2", ""), ("", " >&2")] $ \(noise, cause) -> do
            manualByMenu terminal ("head -c 100000 /dev/zero | tr '\\000' '.'" <> noise
              <> "; printf 'fresh specific cause\\n'" <> cause <> "; exit 8")
            settled terminal ["zeta-fresh | Manual | err | fresh specific cause", "(D)etails"]
            checkRow terminal "zeta-fresh" "err"
            frame <- screen terminal
            assertBool (C.unpack frame) (screenLineCount 68 frame <= 23)
  , testCase "a compact row budgets both streams alongside a separate status failure" $
      forM_ ["alpha", replicate 70 'p' ++ "/alpha"] $ \repoName ->
        withSandbox $ \sandbox -> do
          _ <- newRepo sandbox repoName
          let failure = sandboxRoot sandbox </> "status-failure"
              missing = "absent-settings-file-" <> B.replicate 72 120
          installGitWrapper sandbox
            [ "if [ \"$1\" = status ] && [ -f \"$root/status-failure\" ]; then"
            , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
            , "echo 'fatal: held status witness' >&2; exit 64; fi" ]
          forM_ [False, True] $ \debug ->
            withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
              menu terminal
              writeFile failure ""
              forM_ [("echo ok; cat " <> missing, "stderr"), ("echo ok >&2; cat " <> missing <> " 2>&1", "stdout")] $
                \(command, source) -> do
                  manualByMenu terminal command
                  settled terminal ["Manual | err", "No such file or directory", "Status | err", "held status witness"]
                  frame <- screen terminal
                  let identity = if repoName == "alpha" then "alpha" else "[#1]"
                      alternate = if source == "stderr" then "stdout" else "stderr"
                      hasEvidence row = all (`B.isInfixOf` row)
                        [identity, "Manual | err", alternate <> " ok", "No such file or directory"]
                  assertBool (C.unpack frame) (any hasEvidence (C.lines frame))
                  assertBool (C.unpack frame) (screenLineCount 80 frame <= 13)
                  details <- B.concat <$> linesOfDetails terminal
                  assertBool (C.unpack details) $
                    (alternate <> " | ok") `B.isInfixOf` details
                    && (source <> " | cat: " <> missing <> ": No such file or directory") `B.isInfixOf` details
                  send terminal "d" >> menu terminal
              removeFile failure
  , testCase "compact budgets same-stream and mixed boundary evidence next to a failed status" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        let marker = sandboxRoot sandbox </> "status-failure"
            missing = "absent-settings-file-" <> B.replicate 72 120
            commands =
              [ "cat " <> missing <> "; echo Exiting >&2; exit 31"
              , "echo Exiting >&2; cat " <> missing <> "; exit 31"
              , "cat " <> missing <> " 2>&1; echo Exiting; exit 31"
              , "echo Exiting; cat " <> missing <> " 2>&1; exit 31"
              , "echo loading; cat " <> missing <> "; echo Exiting >&2; exit 31"
              , "echo loading >&2; cat " <> missing <> " 2>&1; echo Exiting; exit 31" ]
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/status-failure\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "echo 'fatal: status competition' >&2; exit 64; fi" ]
        forM_ [False, True] $ \debug ->
          withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            writeFile marker ""
            forM_ commands $ \command -> do
              manualByMenu terminal command
              settled terminal ["alpha | Manual | err", "No such file or directory", "alpha | Status | err", "status competition"]
              frame <- screen terminal
              assertBool (C.unpack frame) $
                any (\row -> all (`B.isInfixOf` row) ["alpha | Manual | err", "No such file or directory"]) (C.lines frame)
                && screenLineCount 80 frame <= 13
            removeFile marker
  , testCase "compact selects real interior diagnostics among longer surrounding updates" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        let marker = sandboxRoot sandbox </> "status-failure"
            missing = "absent-settings-file-" <> B.replicate 72 120
            surroundings =
              [ ("loading", "Exiting")
              , ("loading application resources and repository preferences before the configuration lookup",
                 "finished the application setup check and returning all the requested status information") ]
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/status-failure\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "echo 'fatal: status competition' >&2; exit 64; fi" ]
        forM_ [False, True] $ \debug ->
          withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            writeFile marker ""
            forM_ ["stdout", "stderr"] $ \source ->
              forM_ surroundings $ \(before, after) -> do
                let channel = if source == "stderr" then " >&2" else ""
                    catChannel = if source == "stdout" then " 2>&1" else ""
                    command = "echo '" <> before <> "'" <> channel <> "; cat " <> missing <> catChannel
                      <> "; echo '" <> after <> "'" <> channel <> "; exit 31"
                    selected = source <> " | "
                manualByMenu terminal command
                settled terminal ["alpha | Manual | err", "No such file or directory",
                  "alpha | Status | err", "status competition", "(D)etails"]
                frame <- screen terminal
                assertBool (C.unpack frame) $
                  any (\row -> all (`B.isInfixOf` row) ["alpha | Manual | err", "No such file or directory"]) (C.lines frame)
                  && screenLineCount 80 frame <= 13
                full <- B.concat <$> linesOfDetails terminal
                let fromBefore = snd (B.breakSubstring (selected <> before) full)
                    fromError = snd (B.breakSubstring (selected <> "cat: " <> missing <> ": No such file or directory") fromBefore)
                assertBool (C.unpack full) (not (B.null fromBefore) && not (B.null fromError)
                  && (selected <> after) `B.isInfixOf` fromError)
                send terminal "d" >> menu terminal
            removeFile marker
  , testCase "compact selection keeps distinct evidence beside repeating formatted progress" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        let marker = sandboxRoot sandbox </> "status-failure"
            denial = "Permission denied"
            progress = ["sync: phase " <> C.pack (show n) <> ": checking application resources" | n <- [0 .. 11 :: Int]]
            varied =
              [ "sync: phase " <> C.pack (show n) <> ": " <> activity
              | (n, activity) <- zip [0 :: Int ..] (take 12 (cycle ["reading local settings", "checking remote cache", "loading recent resources"])) ]
            closing = "sync: phase 12: Permission denied while opening the database"
            denialPhase = "sync: phase 12: Permission denied"
            footer = "sync: phase 13: Closing database"
            cases = [denial : progress, take 6 varied ++ [denial] ++ drop 6 varied, progress ++ [denial],
                     progress ++ [closing], varied ++ [closing], progress ++ [denialPhase, footer],
                     progress ++ [footer, denialPhase]]
            cleanup =
              [ "sync: phase " <> C.pack (show n) <> ": " <> activity
              | (n, activity) <- zip [2 :: Int ..]
                  ["Closing database", "Releasing the lock", "Removing temporary files", "Closing logs",
                   "Saving state", "Releasing memory", "Returning to shell"] ]
            colored = "sync: phase 0: Connection refused"
            commandError = "cat: ./missing-cue-file: No such file or directory"
            printLines output = "printf '%s\\n' " <> C.unwords ["'" <> text <> "'" | text <- output]
            withMiddle middle lines' = take 3 lines' ++ [middle] ++ drop 3 lines'
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/status-failure\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "echo 'fatal: status competition' >&2; exit 64; fi" ]
        forM_ [False, True] $ \debug ->
          forM_ [13, 50] $ \height ->
            withProductWindow height 80 sandbox ["--debug" | debug] $ \terminal -> do
              menu terminal
              writeFile marker ""
              forM_ ["stdout", "stderr"] $ \source -> do
                let exercise expected script output = do
                      let command = "{ " <> script <> "; }" <> (if source == "stderr" then " >&2" else "") <> "; exit 31"
                          ordered = B.intercalate "\n" ["  " <> source <> " | " <> text | text <- output]
                      manualByMenu terminal command
                      settled terminal ["alpha | Manual | err", expected, "alpha | Status | err", "status competition"]
                      frame <- screen terminal
                      when (height == 13) $ do
                        let evidence = ["alpha | Manual | err", expected] ++ ["Closing database" | footer `elem` output]
                        assertBool (C.unpack frame) (any (\row -> all (`B.isInfixOf` row) evidence) (C.lines frame))
                      assertBool (C.unpack frame) (not (ordered `B.isInfixOf` frame))
                      assertBool (C.unpack frame) (screenLineCount 80 frame <= height)
                      readDetails terminal [ordered, "Exited with status 31"]
                      send terminal "d" >> menu terminal
                    early = "sync: phase 1: Permission denied" : cleanup
                forM_ (cases ++ [early, withMiddle denialPhase cleanup, cleanup ++ [denialPhase]]) $ \output ->
                  exercise denial (printLines output) output
                exercise "Connection refused"
                  (printLines (take 3 cleanup) <> "; printf '\\377\\033[31m%s\\033[0m\\n' '" <> colored
                    <> "'; " <> printLines (drop 3 cleanup))
                  (withMiddle ("\\xff\\x1b[31m" <> colored <> "\\x1b[0m") cleanup)
                exercise "No such file or directory"
                  (printLines (take 3 cleanup) <> "; cat ./missing-cue-file 2>&1; " <> printLines (drop 3 cleanup))
                  (withMiddle commandError cleanup)
              manualByMenu terminal "printf 'Permission denied\\n' >&2; exit 0"
              settled terminal ["alpha | Status | err", "status competition"]
              successful <- screen terminal
              assertBool (C.unpack successful) (not ("alpha | Manual | err" `B.isInfixOf` successful))
              journalOnly terminal ["Permission denied"] ["alpha | Status | err", "status competition"] ["stderr | Permission denied"]
              removeFile marker
  , testCase "finite table padding follows displayed paths and long selected names have references" $
      withSandbox $ \sandbox -> do
        alpha <- newRepo sandbox "alpha"
        let longName = replicate 225 'z'
            marker = sandboxRoot sandbox </> "status-failure"
        long <- newRepo sandbox longName
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/status-failure\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "echo 'fatal: status competition' >&2; exit 64; fi" ]
        forM_ [False, True] $ \debug ->
          withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            filterBy terminal "n" "alpha"
            writeFile marker ""
            forgetCalls sandbox
            manualByMenu terminal "touch picked-alpha; echo 'fatal: alpha action witness' >&2; exit 37"
            settled terminal ["alpha | Manual | err", "alpha action witness", "alpha | Status | err", "status competition"]
            checkRow terminal "alpha" "err"
            frame <- screen terminal
            assertBool (C.unpack frame) (screenLineCount 80 frame <= 13)
            refreshes sandbox >>= (@?= [repoPath alpha])
            doesFileExist (repoPath long </> "picked-alpha") >>= (@?= False)
            clearFilters terminal
            filterBy terminal "n" "zzzzzzzz"
            forgetCalls sandbox
            manualByMenu terminal "touch picked-long; echo 'fatal: long path action witness' >&2; exit 38"
            settled terminal ["[#2]", "Manual | err", "long path action witness", "Status | err", "status competition"]
            narrowed <- screen terminal
            table <- numberedRows narrowed
            case table of
              ["2" : name : fields] -> assertBool (C.unpack narrowed) ("z" `B.isPrefixOf` name && "err" `elem` fields)
              _ -> assertFailure (C.unpack narrowed)
            assertBool (C.unpack narrowed) (screenLineCount 80 narrowed <= 13)
            refreshes sandbox >>= (@?= [repoPath long])
            doesFileExist (repoPath alpha </> "picked-long") >>= (@?= False)
            details <- B.concat <$> linesOfDetails terminal
            assertBool (C.unpack details) (all (`B.isInfixOf` details)
              ["[#2] " <> C.pack longName, C.pack (repoPath long)])
            removeFile marker
  , testCase "compact references distinguish similar paths and survive filtering" $
      withSandbox $ \sandbox -> do
        let directories = [replicate 54 'a' ++ [unique] ++ replicate 20 'b' ++ "/project" | unique <- "AB"]
        [first, second] <- mapM (newRepo sandbox) directories
        forM_ [False, True] $ \debug -> do
          _ <- fixtureGit sandbox (repoPath second) ["switch", "--", "main"]
          withProductWindow 16 80 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            manualByMenu terminal "echo 'cannot open settings' >&2; exit 23"
            settled terminal ["[#1] project | Manual | err | cannot open settings",
              "[#2] project | Manual | err | cannot open settings"]
            let linked frame = and $
                  [all (`B.isInfixOf` frame) ["[#" <> C.pack (show n) <> "] " <> C.pack path, C.pack (scanRoot sandbox </> path)]
                  | (n, path) <- zip [1 :: Int ..] directories]
            frame <- screen terminal
            table <- numberedRows frame
            map (take 2) table @?= [["1", "project"], ["2", "project"]]
            assertBool (C.unpack frame) (screenLineCount 80 frame <= 16)
            pages <- B.concat <$> linesOfDetails terminal
            assertBool (C.unpack pages) (linked pages)
            send terminal "d" >> menu terminal
            _ <- fixtureGit sandbox (repoPath second) ["switch", "-C", "hidden"]
            send terminal "u" >> menu terminal
            filterBy terminal "b" "main"
            settled terminal ["[#1] project | Manual | err", "[#2] project | Manual | err"]
            narrowed <- screen terminal
            numberedRows narrowed >>= (@?= [["1", "project"]]) . map (take 2)
            filteredPages <- B.concat <$> linesOfDetails terminal
            assertBool (C.unpack filteredPages) (linked filteredPages)
            fixtureGit sandbox (repoPath first) ["branch", "--show-current"] >>= (@?= "main")
  , testCase "literal reference-like repository names stay distinct in the viewport and Details" $
      forM_ ["", replicate 90 'p'] $ \suffix ->
        withSandbox $ \sandbox -> do
          let literalName = "[#2] project" ++ suffix
              literalPrefix = if null suffix then "1 \"[#2] project\"" else "1 \"[#2] project"
          [literal, first, second] <- mapM (newRepo sandbox) [literalName, "a/project", "b/project"]
          forM_ [False, True] $ \debug ->
            withProductWindow 16 80 sandbox ["--debug" | debug] $ \terminal -> do
              menu terminal
              manualByMenu terminal "echo 'cannot open settings' >&2; exit 23"
              settled terminal ["[#2] project | Manual | err", "[#3] project | Manual | err", "cannot open settings"]
              frame <- screen terminal
              table <- numberedRows frame
              let visibleLabel label = length (filter (B.isPrefixOf label . C.unwords) table) == 1
                  mapping text = all (`B.isInfixOf` text)
                    ["[#1] \"" <> C.pack literalName <> "\"", "[#2] a/project", "[#3] b/project"]
                  labels = [literalPrefix, "2 project", "3 project"]
              assertBool (C.unpack frame) $
                all visibleLabel labels && screenLineCount 80 frame <= 16
              detailLines <- linesOfDetails terminal
              let detailRows = takeWhile (/= "Repository paths") (drop 1 (dropWhile (/= "Repositories") detailLines))
                  distinctRow mark = length (filter (B.isPrefixOf mark . C.unwords . C.words) detailRows) == 1
                  fullPaths = map (C.pack . repoPath) [literal, first, second]
              assertBool (show detailLines) (mapping (B.concat detailLines)
                && all (`B.isInfixOf` B.concat detailLines) fullPaths)
              when ("Repositories" `elem` detailLines) $ assertBool (show detailRows) (all distinctRow labels)
              send terminal "d" >> menu terminal
              filterBy terminal "n" "[#2]"
              forgetCalls sandbox
              manualByMenu terminal "touch picked-literal; echo 'fatal: literal selected witness' >&2; exit 27"
              settled terminal ["Manual | err", "literal selected witness"]
              filtered <- screen terminal >>= numberedRows
              assertBool (show filtered) (length filtered == 1 && all (B.isPrefixOf literalPrefix . C.unwords) filtered)
              refreshes sandbox >>= (@?= [repoPath literal])
              mapM (doesFileExist . (</> "picked-literal") . repoPath) [literal, first, second] >>= (@?= [True, False, False])
              filteredDetails <- B.concat <$> linesOfDetails terminal
              assertBool (C.unpack filteredDetails) (mapping filteredDetails)
  , testCase "a real error after progress stays visible when the report fits and when it overflows" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        let inputs =
              [ ("echo loading >&2; echo checking >&2; cat ./absent-settings-file", "stderr")
              , ("echo loading; echo checking; cat ./absent-settings-file 2>&1", "stdout") ]
            reason = "cat: ./absent-settings-file: No such file or directory"
        forM_ [False, True] $ \debug ->
          forM_ [(50, 160), (13, 80)] $ \(height, width) ->
            withProductWindow height width sandbox ["--debug" | debug] $ \terminal -> do
              menu terminal
              forM_ inputs $ \(command, source) -> do
                manualByMenu terminal command
                settled terminal ["alpha | Manual | err", reason, "(D)etails"]
                let linesInOrder = B.intercalate "\n"
                      ["  " <> source <> " | " <> text | text <- ["loading", "checking", reason]]
                frame <- screen terminal
                assertBool (C.unpack frame) (not (linesInOrder `B.isInfixOf` frame))
                assertBool (C.unpack frame) (screenLineCount width frame <= height)
                readDetails terminal [linesInOrder, "Exited with status 1"]
                send terminal "d" >> menu terminal
  , testCase "compact failure keeps available stream reasons together and before metadata" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        let statusMarker = sandboxRoot sandbox </> "forced-status-failure"
            witnesses =
              [ ("echo ok; echo 'cannot open settings' >&2; exit 1", "ok", "cannot open settings",
                   ["stdout | ok", "stderr | cannot open settings"])
              , ("echo ok >&2; echo 'cannot open settings'; exit 1", "ok", "cannot open settings",
                   ["stderr | ok", "stdout | cannot open settings"])
              , ("echo 'Permission denied' >&2; echo Exiting >&2; exit 1", "Permission denied", "Exiting",
                   ["stderr | Permission denied", "stderr | Exiting"]) ]
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/forced-status-failure\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "echo 'fatal: status unavailable witness' >&2; exit 64; fi" ]
        forM_ [False, True] $ \debug ->
          forM_ [13, 30] $ \height ->
            withProductWindow height 80 sandbox ["--debug" | debug] $ \terminal -> do
              menu terminal
              forM_ witnesses $ \(command, first, second, detailed) -> do
                manualByMenu terminal command
                settled terminal ["alpha | Manual | err", first, second, "(D)etails"]
                frame <- screen terminal
                when (height == 13) $ assertBool (C.unpack frame) $
                  any (\row -> all (`B.isInfixOf` row) ["alpha | Manual | err", first, second]) (C.lines frame)
                assertBool (C.unpack frame) (screenLineCount 80 frame <= height)
                readDetails terminal ("Exited with status 1" : detailed)
                send terminal "d" >> menu terminal
              writeFile statusMarker ""
              manualByMenu terminal "echo working; echo 'cannot open settings' >&2; exit 1"
              settled terminal ["alpha | Manual | err", "cannot open settings", "alpha | Status | err", "status unavailable witness"]
              frame <- screen terminal
              assertBool (C.unpack frame) (screenLineCount 80 frame <= height)
              readDetails terminal ["stdout | working", "stderr | cannot open settings", "stderr | fatal: status unavailable witness"]
              removeFile statusMarker
  , testCase "a compact menu keeps a long cause and its notice above metadata" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        forM_ [False, True] $ \debug ->
          forM_ [" >&2", ""] $ \output ->
            withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
              menu terminal
              manualByMenu terminal ("head -c 20000 /dev/zero | tr '\\000' '.'" <> output
                <> "; printf '\\nfatal: blocked-on-index %0100d\\n' 0" <> output <> "; exit 29")
              settled terminal ["alpha | Manual | err | fatal: blocked-on-index", "(D)etails"]
              frame <- screen terminal
              assertBool (C.unpack frame) (screenLineCount 80 frame <= 13)
              readDetails terminal ["fatal: blocked-on-index", "output truncated", "Exited with status 29"]
              send terminal "d" >> menu terminal
              promptBy terminal [("a", "(C)ommit & Push"), ("c", "Message:")]
              send terminal "\r" >> menu terminal
              settled terminal ["alpha | Manual | err | fatal: blocked-on-index", "Commit & Push cancelled: no message"]
  , testCase "two compact causes fit together before exit metadata" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        _ <- newRepo sandbox "bravo"
        forM_ [False, True] $ \debug ->
          withProductWindow 16 80 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            manualByMenu terminal "echo \"cause-$(basename \"$PWD\")\" >&2; exit 33"
            settled terminal ["alpha | Manual | err | cause-alpha", "bravo | Manual | err | cause-bravo", "(D)etails"]
            frame <- screen terminal
            assertBool (C.unpack frame) (screenLineCount 80 frame <= 16)
            readDetails terminal ["stderr | cause-alpha", "stderr | cause-bravo", "Exited with status 33"]
  , testCase "a fitting publish notice keeps long logical lines and the waiting prompt" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let path = repoPath repo
            destination = sandboxRoot sandbox </> "remotes" </> replicate 80 'r' ++ ".git"
        renameDirectory (repoRemote repo) destination
        _ <- fixtureGit sandbox path ["remote", "set-url", "origin", destination]
        write path "a" "change\n"
        writeHook destination "pre-receive" ["echo rejected-at-remote-witness >&2; exit 1"]
        assertBool "the Git destination will wrap in the fixture viewport" (length destination > 68)
        withProductWindow 36 68 sandbox [] $ \terminal -> do
          menu terminal
          _ <- ask terminal "kept locally"
          report <- confirmed terminal
          let entry = about "alpha" report
          assertBool (show entry) (any ("rejected-at-remote-witness" `B.isInfixOf`) entry)
          assertBool (show entry) ("  the branch is 1 commit ahead of origin/main" `elem` entry)
          frame <- screen terminal
          assertBool (C.unpack frame) (screenLineCount 68 frame <= 36)
          send terminal "a"
          waitFor terminal "(C)ommit & Push"
  , testCase "a compact partial publish and independent failed status keep both explanations" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let path = repoPath repo
        write path "a" "change\n"
        writeHook (repoRemote repo) "pre-receive" ["echo remote-rejected-witness >&2; exit 1"]
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/compact-status-fail\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "echo 'fatal: compact status failure' >&2; exit 64; fi" ]
        before <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
        withProductWindow 13 80 sandbox [] $ \terminal -> do
          menu terminal
          _ <- ask terminal "local commit must remain"
          writeFile (sandboxRoot sandbox </> "compact-status-fail") ""
          send terminal "y" >> menu terminal
          settled terminal ["alpha | Commit & Push | err | Committed, push failed, remote state unknown"
            , "alpha | Status | err | fatal: compact status failure", "(D)etails"]
          readDetails terminal ["Commit & Push:", "push failed, remote state unknown", "remote-rejected-witness", "compact status failure"]
          committed sandbox path >>= (@?= [("a", Modified)])
          fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= before)
  , testCase "opaque output stays safe without displacing a readable escaped message" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha"
        forM_ [False, True] $ \debug ->
          withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
            menu terminal
            manualByMenu terminal "printf '\\377\\033[2J\\n' >&2; exit 31"
            settled terminal ["alpha | Manual | err", "\\xff\\x1b[2J", "Exited with status 31"]
            manualByMenu terminal
              "printf '\\033[31mPermission denied while opening the local settings file\\n' >&2; printf '\\377\\033[2J\\n' >&2; exit 31"
            settled terminal ["alpha | Manual | err", "Permission denied"]
            readDetails terminal ["\\x1b[31mPermission denied", "\\xff\\x1b[2J", "Exited with status 31"]
  , testCase "small dashboard prioritizes failure and can page to retained Manual output" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "alpha-good"
        _ <- newRepo sandbox "beta-bad"
        forM_ [[], ["--debug"]] $ \arguments -> withSizedProduct sandbox arguments $ \terminal -> do
          menu terminal
          manualByMenu terminal $ C.intercalate " "
            [ "case $PWD in *beta-bad) printf 'failure at beta with sufficiently long wrapped diagnostic output\\n' >&2;"
            , "printf '\\377\\033[2J\\n' >&2; exit 36;; esac;"
            , "i=0; while [ $i -lt 50 ]; do echo successful-output-line-$i; i=$((i+1)); done"
            ]
          settled terminal ["beta-bad | Manual | err", "failure at beta", "(D)etails"]
          checkRow terminal "beta-bad" "err"
          frame <- screen terminal
          assertBool (C.unpack frame) (screenLineCount 68 frame <= 23)
          journalOnly terminal ["successful-output-line-"]
            ["beta-bad | Manual | err", "\\xff\\x1b[2J", "Exited with status 36"]
            (["stdout | successful-output-line-" <> C.pack (show n) | n <- [0 .. 49 :: Int]]
             ++ ["stderr | \\xff\\x1b[2J"])
          send terminal "u" >> menu terminal
          settled terminal ["beta-bad | Manual | err"]
  ]
  where
    switchByMenu terminal branch = do
      promptBy terminal [("a", "(S)witch"), ("s", "Branch:")]
      send terminal (branch <> "\r") >> menu terminal

manualByMenu :: Terminal -> ByteString -> IO ()
manualByMenu terminal command = do
  promptBy terminal [("a", "(M)anual"), ("m", "Command:")]
  send terminal (command <> "\r") >> menu terminal

addDashboardTag :: Terminal -> ByteString -> IO ()
addDashboardTag terminal tag = do
  promptBy terminal [("t", "(A)dd"), ("a", "Tag:")]
  send terminal (tag <> "\r") >> menu terminal

settled :: Terminal -> [ByteString] -> Assertion
settled terminal expected = do
  frame <- screen terminal
  assertBool (C.unpack frame) ("(Q)uit" `B.isInfixOf` frame && all (`B.isInfixOf` frame) expected)

screenLineCount :: Int -> ByteString -> Int
screenLineCount width = sum . map (\line -> 1 + max 0 (B.length line - 1) `div` width) . C.lines

-- Find the table by its header in ordinary, tight and progress frames.
-- The scan number cannot satisfy an assertion about a change count.
numberedRows :: ByteString -> IO [[ByteString]]
numberedRows frame = do
  let header fields = take 2 fields == ["#", "Name"]
      decimal (number : _ : _) = case C.readInt number of
        Just (index, "") -> index > 0 && C.pack (show index) == number
        _ -> False
      decimal _ = False
  case dropWhile (not . header) (map C.words (C.lines frame)) of
    [] -> assertFailure ("missing # and Name columns in:\n" ++ C.unpack frame)
    _ : more -> do
      let table = takeWhile decimal (dropWhile null more)
          ids = [number | number : _ <- table]
      assertBool (C.unpack frame) (nub ids == ids)
      return table

-- These fixtures use single-word ASCII names and an ASCII table.
-- Match the five cells below Job, including a deliberately blank cell.
-- While polling, a frame or a row can still be arriving.
jobAt :: ByteString -> ByteString -> ByteString -> ByteString -> Bool
jobAt frame number name mark = case dropWhile ((/= ["#", "Name"]) . take 2 . C.words) (C.lines frame) of
  header : rest ->
    let (before,suffix) = B.breakSubstring "Job" header
        rows = takeWhile (not . B.null) (dropWhile B.null rest)
        named = [row | row <- rows, take 2 (C.words row) == [number,name]]
    in case named of
      [row] -> not (B.null suffix) && B.take 5 (B.drop (B.length before) row) == mark <> B.replicate (5 - B.length mark) 32
      _ -> False
  [] -> False

checkRow :: Terminal -> ByteString -> ByteString -> Assertion
checkRow terminal name expected = do
  row <- rowOf terminal name
  assertBool (show (expected, row)) (expected `elem` row)

-- | Fields from Name onward, once the leading scan number has been verified.
rowOf :: Terminal -> ByteString -> IO [ByteString]
rowOf terminal name = do
  frame <- screen terminal
  table <- numberedRows frame
  case [fields | _ : fields@(first:_) <- table, first == name] of
    [row] -> return row
    found -> assertFailure (show (length found) ++ " rows of " ++ C.unpack name ++ " in:\n" ++ C.unpack frame)

checkActionSucceeded :: Terminal -> ByteString -> ByteString -> Assertion
checkActionSucceeded terminal name operation = do
  frame <- screen terminal
  let heading = name <> " | " <> operation
  if operation == "Manual"
    then settled terminal ["Manual #", "1 succeeded", "(J)ournal"]
    else assertBool (C.unpack frame) (heading `elem` C.lines frame)
  row <- rowOf terminal name
  assertBool (C.unpack frame) ("err" `notElem` row && "warn" `notElem` row
    && not (any (`B.isInfixOf` frame) [heading <> " | err", heading <> " | warn"]))

-- | The queries with which the dashboard measures a repository, as opposed to an action's or a preview's.
measuring :: [ByteString] -> Bool
measuring arguments = case arguments of
  ["rev-parse", "--show-ref-format", "--is-inside-work-tree", "--show-cdup", "--absolute-git-dir"] -> True
  "status" : "--porcelain=v2" : _      -> True
  ["symbolic-ref", "--quiet", "HEAD"]  -> True
  ["config", "-z", "--get-regexp", "^branch\\..*\\.merge$"] -> True
  "tag" : "--no-column" : _            -> True
  "describe" : "--tags" : _            -> True
  _                                    -> False

refreshes :: Sandbox -> IO [FilePath]
refreshes sandbox = do
  calls <- recordedCalls sandbox
  return (sort [path | Call path ("status" : _) <- calls])

withSizedProduct :: Sandbox -> [String] -> (Terminal -> IO a) -> IO a
withSizedProduct = withProductWindow 23 68

withProductWindow :: Int -> Int -> Sandbox -> [String] -> (Terminal -> IO a) -> IO a
withProductWindow height width sandbox arguments action = do
  productPath <- productExecutable
  let environment = productEnvironment sandbox
      size = "stty rows " ++ show height ++ " cols " ++ show width
  requireSafeRepositories sandbox environment (scanRoot sandbox)
  onTerminal environment (sandboxRoot sandbox) "/bin/sh"
    (["-c", size ++ " && exec \"$@\"", "sh", productPath, "--path", scanRoot sandbox] ++ arguments) action

readDetails :: Terminal -> [ByteString] -> Assertion
readDetails terminal expected = do
  visible <- B.intercalate "\n" <$> linesOfDetails terminal
  assertBool (C.unpack visible) (all (`B.isInfixOf` visible) expected)

-- | Read each page once and leave the last one visible. Find the title
-- and the last navigation bar so that wrapped output is still evidence.
linesOfDetails, linesOfJournal :: Terminal -> IO [ByteString]
linesOfDetails = viewLines "d" "Details"
linesOfJournal = viewLines "j" "Journal"

viewLines :: ByteString -> ByteString -> Terminal -> IO [ByteString]
viewLines key title terminal = do
  (total, first) <- viewPage terminal key title 1
  following <- forM [2 .. total] $ \index -> do
    (count, body) <- viewPage terminal "n" title index
    count @?= total
    return body
  return (concat (first : following))

viewPage :: Terminal -> ByteString -> ByteString -> Int -> IO (Int, [ByteString])
viewPage terminal key title index = do
  let prefix = title <> " " <> C.pack (show index) <> "/"
      dropGap ("":more) = more
      dropGap other = other
  send terminal key
  waitForAll terminal [prefix, "(Q)uit"]
  waitKeyRead terminal
  frame <- screen terminal
  case dropWhile (not . B.isPrefixOf prefix) (C.lines frame) of
    heading : rest
      | Just (count, "") <- C.readInt (B.drop (B.length prefix) heading)
      , count >= index
      , _ : content <- dropWhile (not . B.isPrefixOf "(N)ext") (reverse rest)
      -> return (count, dropGap (reverse (dropGap content)))
    _ -> assertFailure (C.unpack frame)

-- Ignore the echoed command and its text in the Journal. Check only the
-- newest invocation, even if an older one printed exactly the same bytes.
newestJournal :: Terminal -> IO [ByteString]
newestJournal terminal = do
  body <- linesOfJournal terminal
  send terminal "j" >> menu terminal
  let invocation = B.isPrefixOf "Manual #"
      target = B.isPrefixOf "[#" . C.dropWhile (== ' ')
  case dropWhile (not . invocation) body of
    _ : rest | targets@(_:_) <- dropWhile (not . target) (takeWhile (not . invocation) rest) -> return targets
    _ -> assertFailure (show body)

-- Check the content separately from the stream label. Losing the label
-- must not be enough to hide a leak, nor may the command count as output.
journalOnly :: Terminal -> [ByteString] -> [ByteString] -> [ByteString] -> Assertion
journalOnly terminal private retained expected = do
  frame <- screen terminal
  details <- linesOfDetails terminal
  forM_ [frame, B.concat details] $ \visible ->
    assertBool (C.unpack visible) (not (any (`B.isInfixOf` visible) private))
  assertBool (show details) (all (`B.isInfixOf` B.concat details) retained)
  journal <- newestJournal terminal
  let ordered [] _ = True
      ordered (line : more) remaining =
        let (_, found) = B.breakSubstring line remaining
        in not (B.null found) && ordered more (B.drop (B.length line) found)
  assertBool (show journal) (ordered expected (B.concat journal))

manualCollisions :: TestTree
manualCollisions = testGroup "Manual shell collisions" (map comparison cases)
  where
    cases :: [(String, [ByteString])]
    cases =
      [ ("git switch -c feature-x", ["switch", "-c", "feature-x"])
      , (" git switch -c feature-x", ["switch", "-c", "feature-x"])
      , ("git switch topic", ["switch", "topic"])
      , ("git switch topic ", ["switch", "topic"])
      , ("git switch \"topic\"", ["switch", "topic"])
      , ("git switch topic && touch CHAINED", ["switch", "topic"])
      , ("git commit-and-push msg", ["commit-and-push", "msg"])
      , ("git fetch --all", ["fetch", "--all"])
      , ("tag add X", [])
      , ("tag clear", [])
      , ("update", [])
      , ("lazygit", [])
      , ("git switch main && touch marker", ["switch", "main"])
      , ("git commit-and-push text", ["commit-and-push", "text"])
      , ("tag remove seeded", []) ]
    comparison (command, expectedGit) = testCase (show command) $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "actual"
      control <- newClone sandbox repo "control"
      _ <- fixtureGit sandbox control ["update-ref", "--no-deref", "-d", "refs/remotes/origin/HEAD"]
      let path = repoPath repo
          environment = productEnvironment sandbox
      forM_ [path, control] $ \directory -> do
        _ <- fixtureGit sandbox directory ["branch", "topic"]
        return ()
      forM_ ["tag", "update", "lazygit"] $ \helper -> do
        let bin = sandboxRoot sandbox </> "bin" </> helper
        writeProgram bin ["#!/bin/sh", "printf '%s\\n' \"$0\" \"$@\" > helper-ran", "printf 'shell helper " ++ helper ++ "\\n'"]
      requireSafeRepositories sandbox environment control
      remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
      (code, out, err) <- readCreateProcessWithExitCode
        (fixtureProcess "/bin/sh" ["-c", command]) { cwd = Just control, env = Just environment } ""
      forgetCalls sandbox
      withProduct sandbox ["--no-startup-refresh"] $ \terminal -> do
        menu terminal
        refreshes sandbox >>= (@?= [])
        addDashboardTag terminal "seeded"
        refreshes sandbox >>= (@?= [])
        manualByMenu terminal (C.pack command)
        case code of
          ExitSuccess -> checkActionSucceeded terminal "actual" "Manual"
          ExitFailure n -> settled terminal ["actual | Manual | err", "Exited with status " <> C.pack (show n)]
        let wanted = [(source, C.pack line) | (source, output) <- [("stdout", out), ("stderr", err)]
                                           , line <- lines output, not (null line)]
            streamed = [source <> " | " <> text | (source, text) <- wanted]
        case code of
          ExitSuccess -> journalOnly terminal (map snd wanted) [] streamed
          ExitFailure n -> journalOnly terminal [] ("Exited with status " <> C.pack (show n) : streamed) streamed
        refreshes sandbox >>= (@?= [path])
        calls <- recordedCalls sandbox
        let invocations = [args | Call directory args <- calls, directory == path, not (measuring args)]
        invocations @?= [expectedGit | not (null expectedGit)]
        checkRow terminal "actual" "seeded"
      forM_ [["symbolic-ref", "HEAD"], ["for-each-ref", "--format=%(refname) %(objectname)"]
            , ["ls-files", "--stage"], ["status", "--porcelain"]] $ \query -> do
        expected <- fixtureGit sandbox control query
        fixtureGit sandbox path query >>= (@?= expected)
      forM_ ["CHAINED", "marker", "helper-ran"] $ \file -> do
        let actualFile = path </> file
            expectedFile = control </> file
        expected <- doesFileExist expectedFile
        doesFileExist actualFile >>= (@?= expected)
        when expected $ B.readFile expectedFile >>= \bytes -> B.readFile actualFile >>= (@?= bytes)
      fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)

publishTransportTests :: TestTree
publishTransportTests = testGroup "publication transport"
  [ testCase "a multi-digit warning fits above a wrapped menu and retains the hidden target" $
      withSandbox $ \sandbox -> do
        forM_ [10..20::Int] $ \i -> void (newRepo sandbox ("aa-" ++ show i))
        repo <- newRepo sandbox "work"
        withProductWindow 11 50 sandbox ["--no-startup-refresh","--debug"] $ \terminal -> do
          menu terminal
          filterBy terminal "n" "work"
          clearHolder sandbox
          withHolderCleanup sandbox $ do
            manualByMenu terminal ("root=$GIT_CEILING_DIRECTORIES; echo capture-probe; (" <> C.pack holder <>
              ") >/dev/null & echo $! > \"$root/holder.pid\"; exit 0")
            holderLive sandbox
            frame <- screen terminal
            table <- numberedRows frame
            map (take 2) table @?= [["12","work"]]
            checkRow terminal "work" "warn"
            settled terminal ["Manual | warn","(D)etails","(J)ournal"]
            assertBool (C.unpack frame) (screenLineCount 50 frame < 11 && not ("capture-probe" `B.isInfixOf` frame))
            clearFilters terminal
            filterBy terminal "n" "aa-10"
            journalOnly terminal ["capture-probe"] ["[#12] work | Manual | warn", "stderr | capture incomplete"]
              ["[#12] work", C.pack (repoPath repo), "stdout | capture-probe", "stderr ! capture incomplete"]
          refreshes sandbox >>= (@?= [repoPath repo])
          send terminal "q" >> waitExit terminal >>= (@?= ExitSuccess)
  , testCase "a successful Manual mutation with an incomplete capture warns beside a failed status" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let file = repoPath repo </> "a"
            statusMarker = sandboxRoot sandbox </> "fail-status"
            command = C.unwords
              [ "root=$GIT_CEILING_DIRECTORIES; printf 'mutated\\n' >> a;"
              , "printf 'completed-work\\n'; printf 'noted-before-exit\\n' >&2;"
              , "(" <> C.pack holder <> ") >/dev/null & echo $! > \"$root/holder.pid\"; exit 0" ]
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/fail-status\" ]; then"
          , "  echo 'fatal: status competition' >&2; exit 64; fi" ]
        forM_ [False, True] $ \debug -> withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          forM_ [False, True] $ \competing -> do
            when competing (writeFile statusMarker "")
            original <- B.readFile file
            clearHolder sandbox
            withHolderCleanup sandbox $ do
              manualByMenu terminal command
              settled terminal (["alpha | Manual | warn | Succeeded (capture incomplete)"]
                ++ [text | competing, text <- ["alpha | Status | err", "status competition"]])
              holderLive sandbox
              checkRow terminal "alpha" (if competing then "err" else "warn")
              B.readFile file >>= (@?= original <> "mutated\n")
              ready <- screen terminal
              assertBool (C.unpack ready) (screenLineCount 80 ready <= 13)
              let warning = "stderr | capture incomplete: pipe still open after exit"
              journalOnly terminal ["completed-work", "noted-before-exit"]
                ["Exited successfully (capture incomplete)", warning]
                ["stdout | completed-work", "stderr | noted-before-exit", "stderr ! capture incomplete: pipe still open after exit"]
            when competing $ do
              removeFile statusMarker
              send terminal "u" >> menu terminal
              checkRow terminal "alpha" "warn"
            manualByMenu terminal "printf 'clean replacement\\n'"
            checkActionSucceeded terminal "alpha" "Manual"
            journalOnly terminal ["clean replacement"] [] ["stdout | clean replacement"]
          manualByMenu terminal "kill -TERM $$"
          settled terminal ["alpha | Manual | err", "Terminated by signal 15"]
  , testCase "a successful built-in switch warns, and incomplete status leaves earlier counts" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let path = repoPath repo
            statusMarker = sandboxRoot sandbox </> "hold-status"
        _ <- fixtureGit sandbox path ["branch", "topic"]
        installGitWrapper sandbox
          [ "if { [ \"$1\" = switch ] && [ \"$3\" = topic ]; } || { [ \"$1\" = status ] && [ -f \"$root/hold-status\" ]; }; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  echo 'diagnostic before exit' >&2"
          , "  (" ++ holder ++ ") >/dev/null & echo $! > \"$root/holder.pid\"; exit 0; fi" ]
        withProductWindow 13 80 sandbox [] $ \terminal -> do
          menu terminal
          withHolderCleanup sandbox $ do
            promptBy terminal [("a", "(S)witch"), ("s", "Branch:")]
            send terminal "topic\r" >> menu terminal
            settled terminal ["alpha | Switch | warn", "Exited successfully (capture incomplete)",
                              "stderr | diagnostic before exit", "stderr | capture incomplete: pipe still open after exit"]
            checkRow terminal "alpha" "warn"
            full <- screen terminal
            assertBool (C.unpack full) (screenLineCount 80 full < 13)
            resizeTerminal terminal 10 80
            send terminal "x" >> menu terminal
            settled terminal ["alpha | Switch | warn | Succeeded (capture incomplete)"]
            short <- screen terminal
            assertBool (C.unpack short) (screenLineCount 80 short < 10)
            resizeTerminal terminal 13 80
            holderLive sandbox
            checkRow terminal "alpha" "warn"
            fixtureGit sandbox path ["branch", "--show-current"] >>= (@?= "topic")
            calls <- recordedCalls sandbox
            length [() | Call from ["switch", "--", "topic"] <- calls, from == path] @?= 1
            clear <- screen terminal
            assertBool (C.unpack clear) (screenLineCount 80 clear <= 13)
          clearHolder sandbox
          write path "a" "modified while counts are stale\n"
          writeFile statusMarker ""
          withHolderCleanup sandbox $ do
            send terminal "u" >> menu terminal
            settled terminal ["alpha | Status | err | Unavailable (capture incomplete)"]
            holderLive sandbox
            rowOf terminal "alpha" >>= (@?= ["alpha", "topic", "stale,", "no", "upstream", "-", "-", "err"])
            readDetails terminal ["alpha | Switch | warn", "stderr | diagnostic before exit"]
            send terminal "d" >> menu terminal
          removeFile statusMarker
          send terminal "u" >> menu terminal
          checkRow terminal "alpha" "1"
          checkRow terminal "alpha" "warn"
          promptBy terminal [("a", "(S)witch"), ("s", "Branch:")]
          send terminal "main\r" >> menu terminal
          checkActionSucceeded terminal "alpha" "Switch"
  , testCase "incomplete required status keeps its stderr context and earlier counts" $
      forM_ [False, True] $ \debug -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "alpha"
        let path = repoPath repo
            root = sandboxRoot sandbox
            heldStatus = root </> "held-status"
            heldTag = root </> "held-tag"
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/held-status\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  echo stale-index >&2"
          , "  (" ++ holder ++ ") >/dev/null & echo $! > \"$root/holder.pid\"; exit 0; fi"
          , "if [ \"$1\" = describe ] && [ -f \"$root/held-tag\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  (" ++ holder ++ ") 2>/dev/null & echo $! > \"$root/holder.pid\"; exit 0; fi" ]
        withProductWindow 13 80 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          writeFile heldStatus ""
          forgetCalls sandbox
          withHolderCleanup sandbox $ do
            manualByMenu terminal "printf 'tracked change\\n' > a; echo manual-failure >&2; exit 31"
            settled terminal ["alpha | Manual | err | manual-failure", "alpha | Status | err | Unavailable (capture incomplete) | stderr stale-index"]
            holderLive sandbox
            ready <- screen terminal
            assertBool (C.unpack ready) (screenLineCount 80 ready <= 13)
            rowOf terminal "alpha" >>= (@?= ["alpha", "main", "stale", "err"])
            refreshes sandbox >>= (@?= [path])
            details <- B.intercalate "\n" <$> linesOfDetails terminal
            assertBool (C.unpack details) (all (`B.isInfixOf` details)
              [ "alpha | Manual | err", "stderr | manual-failure", "alpha | Status | err"
              , "Status data unavailable (capture incomplete)", "stderr | stale-index"
              , "stderr | capture incomplete: pipe still open after exit" ]
              && not ("# branch.oid" `B.isInfixOf` details))
            send terminal "d" >> menu terminal
          removeFile heldStatus
          send terminal "u" >> menu terminal
          checkRow terminal "alpha" "1"
          recovered <- screen terminal
          assertBool (C.unpack recovered) (not ("alpha | Status | err" `B.isInfixOf` recovered))
          _ <- fixtureGit sandbox path ["tag", "-am", "exact tag witness", "exact"]
          _ <- fixtureGit sandbox path ["switch", "--detach"]
          clearHolder sandbox
          writeFile heldTag ""
          withHolderCleanup sandbox $ do
            send terminal "u" >> menu terminal
            settled terminal ["alpha | Status exact tag | err | Unavailable (capture incomplete)"]
            holderLive sandbox
            checkRow terminal "alpha" "main"
            details <- B.intercalate "\n" <$> linesOfDetails terminal
            assertBool (C.unpack details) ("stdout | capture incomplete: pipe still open after exit" `B.isInfixOf` details
              && not ("stdout | exact" `B.isInfixOf` details))
            send terminal "d" >> menu terminal
          removeFile heldTag
          send terminal "u" >> menu terminal
          checkRow terminal "alpha" "exact"
  , testCase "Git applies a full path prefix then closes an incomplete add feed" $
      incompleteAdd False False
  , testCase "a descendant holding stdin cannot delay a known partial add or permit a commit" $
      incompleteAdd True False
  , testCase "Ctrl-C during an incomplete add feed leaves the prefix staged and stops publication" $
      incompleteAdd False True
  , testCase "post-commit machine capture loss cannot authorize a push or index removal" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "head-unclear"
        let path = repoPath repo
        _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl",
          "file://owner:BEGIN-QUERY-%43REDENTIAL-END@localhost" ++ repoRemote repo]
        write path "a" "modified\n"
        write path "new" "untracked\n"
        installGitWrapper sandbox
          [ "if [ \"$1\" = commit ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\"; : > \"$root/committed\"; exit 0; fi"
          , "if [ -f \"$root/committed\" ] && [ \"$1 $2 $3 $4\" = 'rev-parse --verify --quiet HEAD^{commit}' ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  (" ++ holder ++ ") & echo $! > \"$root/holder.pid\"; exit 0; fi"
          , "if [ -f \"$root/committed\" ] && [ \"$1 $2\" = 'diff-index --cached' ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  cat ./missing-for-index 2>&1"
          , "  echo 'index-inspection-witness BEGIN-QUERY-CREDENTIAL-END' >&2; exit 58; fi" ]
        baseline <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
        withProductWindow 40 120 sandbox [] $ \terminal -> withHolderCleanup sandbox $ do
          menu terminal
          _ <- ask terminal "made before read loss"
          _ <- send terminal "u" >> question terminal
          _ <- confirmed terminal
          settled terminal ["head-unclear | Commit & Push | err", "nothing was pushed"]
          holderLive sandbox
          fixtureGit sandbox path ["rev-parse", "HEAD~1"] >>= (@?= baseline)
          committed sandbox path >>= (@?= [("a", Modified), ("new", Added)])
          fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)
          calls <- recordedCalls sandbox
          assertBool (show calls) (any (\(Call _ args) -> args == ["rev-parse", "--verify", "--quiet", "HEAD^{commit}"]) calls)
          length [() | Call from ("diff-index" : "--cached" : _) <- calls, from == path] @?= 1
          assertBool (show calls) (not (any (\(Call _ args) -> any (`elem` args) ["push", "--force-remove"]) calls))
          readDetails terminal ["Index inspection (git diff-index): stdout | cat: ./missing-for-index: No such file or directory",
            "stderr | index-inspection-witness ***", "they may still be staged: new"]
          assertQueryCanariesHidden terminal
  , testCase "uncertain commit recovery distinguishes valid and malformed raw index evidence" $
      forM_ [False, True] $ \malformed -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            root = sandboxRoot sandbox
            address = "file://owner:BEGIN-QUERY-%43REDENTIAL-END@localhost" ++ repoRemote repo
        _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl", address]
        original <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        write path "a" "committed before preview\n"
        commitAll sandbox path "checkpoint before confirmed action"
        write path "a" "changed again\n"
        write path "added" "staged by confirmed input\n"
        writeHook (path </> ".git") "pre-commit"
          ["git update-ref refs/heads/main " ++ C.unpack original, "echo precommit-moved-head >&2; exit 1"]
        installGitWrapper sandbox
          [ "if [ \"$1 $2\" = 'diff-index --cached' ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" > \"$root/real-inspection\" || exit \"$?\""
          , if malformed then "  printf ':no no bad bad M\\0BEGIN-QUERY-CREDENTIAL-END\\0'; echo 'error: unable to inspect staged changes' >&2; exit 0; fi"
              else "  cat \"$root/real-inspection\"; exit 0; fi" ]
        remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
        withProductWindow 40 120 sandbox [] $ \terminal -> do
          menu terminal
          _ <- ask terminal "checked before uncertain commit"
          _ <- send terminal "u" >> question terminal
          forgetCalls sandbox
          _ <- confirmed terminal
          settled terminal ["queried | Commit & Push | err", "nothing was pushed", "they may still be staged: added"]
          actual <- B.readFile (root </> "real-inspection")
          assertBool "the real query found the added path" ("added" `elem` B.split 0 actual)
          fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= original)
          fixtureGit sandbox path ["diff", "--cached", "--name-only"] >>= (@?= "a\nadded")
          fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)
          calls <- recordedCalls sandbox
          length [() | Call from ("diff-index" : "--cached" : _) <- calls, from == path] @?= 1
          sort (publishWrites calls) @?= sort [["update-index", "--add", "-z", "--stdin"], ["commit", "-a", "-m", "checked before uncertain commit"]]
          records <- B.intercalate "\n" <$> linesOfDetails terminal
          let protocolReason = "Index inspection (git diff-index): Git diff-index returned invalid index data"
          assertBool (C.unpack records) ("precommit-moved-head" `B.isInfixOf` records
            && "they may still be staged: added" `B.isInfixOf` records
            && (protocolReason `B.isInfixOf` records) == malformed
            && ("stderr | error: unable to inspect staged changes" `B.isInfixOf` records) == malformed)
          assertQueryCanariesHidden terminal
          raw <- transcript terminal
          assertBool "the malformed record header reached the terminal" (not (":no no bad bad M" `B.isInfixOf` raw))
  , testCase "failed push retains safe distance diagnostics from either stream without retrying" $
      forM_ ["stdout", "stderr", "both", "long", "tool", "system", "raw", "mixed", "incomplete", "overflow", "malformed" :: String] $ \source -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "distanced"
        let path = repoPath repo
            diagnosis = "echo 'fatal: DISTANCE-WITNESS BEGIN-QUERY-CREDENTIAL-END'"
            second = "echo 'warning: secondary distance witness BEGIN-QUERY-%43REDENTIAL-END' >&2"
            longOperand = concatMap (('/' :) . replicate 172) ("abcd" :: String)
            (output, reasons) = case source of
              "stdout" -> (diagnosis ++ "; exit 42", ["stdout | fatal: DISTANCE-WITNESS ***"])
              "stderr" -> (diagnosis ++ " >&2; exit 42", ["stderr | fatal: DISTANCE-WITNESS ***"])
              "both" -> (diagnosis ++ "; " ++ second ++ "; exit 42",
                ["stdout | fatal: DISTANCE-WITNESS ***", "stderr | warning: secondary distance witness ***"])
              "long" -> ("echo 'fatal: long-readback-witness BEGIN-QUERY-CREDENTIAL-END [line middle omitted] "
                ++ longOperand ++ ": Permission denied'; exit 42",
                ["stdout | fatal: long-readback-witness *** [line middle omitted]", "Permission denied"])
              "tool" -> ("exec cat ./missing-index 2>&1", ["stdout | cat: ./missing-index: No such file or directory"])
              "system" -> ("echo 'worker: connection reset BEGIN-QUERY-CREDENTIAL-END'; exit 42",
                ["stdout | worker: connection reset ***"])
              "raw" -> ("echo 'unclassified-machine-value'; exit 42", ["stdout | Unclassified stdout was withheld"])
              "mixed" -> ("printf 'machine-path\\0fatal: false-record-witness BEGIN-QUERY-CREDENTIAL-END\\n'; " ++ second ++ "; exit 42",
                ["stderr | warning: secondary distance witness ***"])
              "incomplete" -> ("echo 'fatal: incomplete-stdout-witness followed by enough text to reach the output projection'; ("
                ++ holder ++ ") 2>/dev/null & echo $! > \"$root/holder.pid\"; exit 42",
                ["stdout | Unclassified stdout was withheld", "capture incomplete: pipe still open after exit"])
              "overflow" -> ("echo '99999999999999999999999999'; echo 'error: unable to inspect distance' >&2; exit 0",
                ["Git rev-list returned an invalid ahead count", "stderr | error: unable to inspect distance"])
              _ -> ("echo 'invalid-count BEGIN-QUERY-CREDENTIAL-END'; echo 'error: unable to inspect distance' >&2; exit 0",
                ["Git rev-list returned an invalid ahead count", "stderr | error: unable to inspect distance"])
        _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl",
          "file://owner:BEGIN-QUERY-%43REDENTIAL-END@localhost" ++ repoRemote repo]
        write path "a" "modified\n"
        writeHook (repoRemote repo) "pre-receive" ["echo real-push-refusal >&2; exit 1"]
        installGitWrapper sandbox
          [ "if [ \"$1 $2\" = 'rev-list --count' ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  " ++ output ++ "; fi" ]
        headBefore <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
        withProductWindow 28 120 sandbox [] $ \terminal -> withHolderCleanup sandbox $ do
          menu terminal
          _ <- ask terminal "kept after refusal"
          forgetCalls sandbox
          _ <- confirmed terminal
          settled terminal ["distanced | Commit & Push | err", "push failed"]
          when (source == "incomplete") (holderLive sandbox)
          fixtureGit sandbox path ["rev-parse", "HEAD~1"] >>= (@?= headBefore)
          committed sandbox path >>= (@?= [("a", Modified)])
          fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)
          calls <- recordedCalls sandbox
          length [() | Call from ("rev-list" : "--count" : _) <- calls, from == path] @?= 1
          length [() | Call from ("push" : _) <- calls, from == path] @?= 1
          readDetails terminal (["real-push-refusal", "how far the branch is ahead could not be read",
            "Distance readback (git rev-list):"] ++ reasons)
          assertQueryCanariesHidden terminal
          raw <- transcript terminal
          assertBool "machine-only readback contents reached the terminal" $
            not (any (`B.isInfixOf` raw) ["unclassified-machine-value", "invalid-count", "machine-path",
              "false-record-witness", "incomplete-stdout-witness", "99999999999999999999999999", "said nothing"])
  , testCase "confirmed HEAD queries mask raw and encoded secrets before both stream cuts" $
      forM_ [False, True] $ \debug -> forM_ ["stdout", "stderr" :: String] $ \source -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            root = sandboxRoot sandbox
            encoded = "BEGIN-QUERY-%43REDENTIAL-END"
            decoded = "BEGIN-QUERY-CREDENTIAL-END"
            destination = "file://owner:" <> encoded <> "@localhost" <> C.pack (repoRemote repo)
        _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl", C.unpack destination]
        write path "a" "modified\n"
        headBefore <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
        let machinePrefix = if source == "stdout" then B.length headBefore + 1 else 0
            message = queryCutMessage machinePrefix encoded decoded
        assertBool "the encoded and decoded canaries cross the original two cuts"
          (tokenCrosses 4096 encoded (B.replicate machinePrefix 32 <> message)
            && tokenCrosses (B.length message - 8192) decoded message)
        B.writeFile (root </> "query-diagnostic") message
        installGitWrapper sandbox
          [ "if [ \"$1\" = commit ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\"; : > \"$root/committed\"; exit 0; fi"
          , "if [ \"$1 $2 $3 $4\" = 'rev-parse --verify --quiet HEAD^{commit}' ] && [ -f \"$root/committed\" ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  cat \"$root/query-diagnostic\"" ++ if source == "stderr" then " >&2" else ""
          , "  (" ++ holder ++ ") " ++ (if source == "stderr" then ">/dev/null" else "2>/dev/null")
            ++ " & echo $! > \"$root/holder.pid\"; exit 0; fi" ]
        withProductWindow 28 120 sandbox ["--debug" | debug] $ \terminal -> do
          menu terminal
          _ <- ask terminal "checked before read loss"
          forgetCalls sandbox
          withHolderCleanup sandbox $ do
            _ <- confirmed terminal
            settled terminal ["queried | Commit & Push | err | Commit unclear, no push"]
            holderLive sandbox
            fixtureGit sandbox path ["rev-parse", "HEAD~1"] >>= (@?= headBefore)
            committed sandbox path >>= (@?= [("a", Modified)])
            fixtureGit sandbox path ["diff", "--cached", "--name-only"] >>= (@?= "")
            fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)
            calls <- recordedCalls sandbox
            length [() | Call from ["rev-parse", "--verify", "--quiet", "HEAD^{commit}"] <- calls, from == path] @?= 1
            publishWrites calls @?= [["commit", "-a", "-m", "checked before read loss"]]
            readDetails terminal ["nothing was pushed", "query opening witness", "fatal: query middle witness *** ***",
              "query ending witness", "output truncated", "capture incomplete: pipe still open after exit"]
            assertQueryCanariesHidden terminal
            send terminal "d" >> menu terminal
          removeFile (root </> "committed")
          forgetCalls sandbox
          _ <- ask terminal "publish the existing commit"
          _ <- confirmed terminal
          fixtureGit sandbox path ["rev-parse", "HEAD~1"] >>= (@?= headBefore)
          assertPublished sandbox repo [("a", Modified)]
          calls <- recordedCalls sandbox
          length (publishWrites calls) @?= 1
          assertQueryCanariesHidden terminal
  , testCase "confirmed revalidation refuses without printing cut machine diagnostics" $
      forM_ [("status", False), ("status", True), ("diff", True)] $ \(query, malformed) -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            root = sandboxRoot sandbox
            encoded = "BEGIN-QUERY-%43REDENTIAL-END"
            decoded = "BEGIN-QUERY-CREDENTIAL-END"
            address = "file://owner:" <> encoded <> "@localhost" <> C.pack (repoRemote repo)
            malformedRecord = "bad " <> B.replicate 44 120 <> decoded <> "\0"
            expectedPrefix = if query == "status" then ["--no-optional-locks", "status"]
              else ["-c", "diff.autoRefreshIndex=false", "diff"]
        _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl", C.unpack address]
        write path "a" "modified\n"
        B.writeFile (root </> "invalid-record") malformedRecord
        B.writeFile (root </> "query-diagnostic") (queryCutMessage 0 encoded decoded)
        installGitWrapper sandbox
          [ (if query == "status" then "if [ \"$1 $2\" = '--no-optional-locks status' ]"
                else "if [ \"$1 $2 $3\" = '-c diff.autoRefreshIndex=false diff' ]") ++ " && [ -f \"$root/revalidate\" ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , if malformed then
              (if query == "status" then "  \"$root/bin/real-git\" \"$@\" || exit \"$?\"; " else "  ")
              ++ "cat \"$root/invalid-record\"; exit 0; fi"
            else "  cat \"$root/query-diagnostic\" >&2; exit 67; fi" ]
        before <- snapshot sandbox path
        withProductWindow 28 120 sandbox [] $ \terminal -> do
          menu terminal
          _ <- ask terminal "checked before revalidation"
          forgetCalls sandbox
          writeFile (root </> "revalidate") ""
          _ <- confirmed terminal
          settled terminal (["queried | Commit & Push | err"] ++ ["Refused after the preview" | not malformed])
          if malformed
            then readDetails terminal ["changed since the preview", "git " <> query <> ": unexpected record"]
            else readDetails terminal ["changed since the preview", "query opening witness", "fatal: query middle witness *** ***",
              "query ending witness", "output truncated"]
          assertQueryCanariesHidden terminal
          snapshot sandbox path >>= assertUnchanged "index, worktree and refs" before
          calls <- recordedCalls sandbox
          assertBool (show calls) (any (\(Call from args) -> from == path && expectedPrefix `isPrefixOf` args) calls)
          publishWrites calls @?= []
  , testCase "unfinished publication porcelain cannot authorize a shortened untracked path" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            root = sandboxRoot sandbox
            flag = root </> "cut-path"
            oddName = "untracked\nwith\ttab-suffix"
            statusArgs = ["--no-optional-locks", "status", "--porcelain=v2", "-z", "--branch", "--ahead-behind",
              "--no-renames", "--untracked-files=all", "--ignore-submodules=dirty"]
            reason = "git status: incomplete records"
            witness = "error: status pathname reply was cut"
        createDirectoryIfMissing True (path </> ".git/info")
        appendFile (path </> ".git/info/exclude") "\nuntracked\n"
        write path "untracked" "existing ignored prefix\n"
        write path oddName "the real untracked file\n"
        complete <- fixtureGit sandbox path statusArgs
        case B.stripSuffix "\nwith\ttab-suffix\0" complete of
          Just clipped | "? untracked" `B.isSuffixOf` clipped -> B.writeFile (root </> "cut-machine-path") clipped
          _ -> assertFailure (show complete)
        installGitWrapper sandbox
          [ "if [ \"$1 $2\" = '--no-optional-locks status' ] && [ -f \"$root/cut-path\" ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  cat \"$root/cut-machine-path\"; echo 'error: status pathname reply was cut' >&2; exit 0; fi" ]
        before <- snapshot sandbox path
        remoteBefore <- remoteReferences sandbox (repoRemote repo)
        let assertNoWrite = do
              snapshot sandbox path >>= assertUnchanged "preview and revalidation leave index, files and refs unchanged" before
              remoteReferences sandbox (repoRemote repo) >>= (@?= remoteBefore)
              calls <- recordedCalls sandbox
              length [() | Call from args <- calls, from == path, args == map C.pack statusArgs] @?= 1
              publishWrites calls @?= []
        withProductWindow 40 120 sandbox [] $ \terminal -> do
          menu terminal
          forgetCalls sandbox
          writeFile flag ""
          _ <- ask terminal "cut preview must refuse"
          refused <- screen terminal
          assertBool (C.unpack refused) (all (`B.isInfixOf` refused) ["Nothing to publish.", reason, witness]
            && not ("Will be changed" `B.isInfixOf` refused))
          send terminal "x" >> menu terminal
          assertNoWrite
          removeFile flag
          _ <- ask terminal "cut revalidation must refuse"
          completePreview <- send terminal "u" >> question terminal
          assertBool (show completePreview) (any ("untracked\\nwith\\ttab-suffix" `B.isInfixOf`) completePreview)
          forgetCalls sandbox
          writeFile flag ""
          _ <- confirmed terminal
          settled terminal ["queried | Commit & Push | err"]
          assertNoWrite
          readDetails terminal ["changed since the preview", reason, witness]
          send terminal "d" >> menu terminal
          removeFile flag
          _ <- ask terminal "publish the exact complete path"
          _ <- send terminal "u" >> question terminal
          forgetCalls sandbox
          _ <- confirmed terminal
          assertPublished sandbox repo [(C.pack oddName, Added)]
          B.readFile (path </> "untracked") >>= (@?= "existing ignored prefix\n")
          calls <- recordedCalls sandbox
          sort [operation | operation : _ <- publishWrites calls] @?= ["commit", "push", "update-index"]
  , testCase "confirmed query masking is repository local and leaves complete machine addresses exact" $
      withSandbox $ \sandbox -> do
        let first = "ALPHA-ADDRESS-%53YNTHETIC"
            second = "BETA-ADDRESS-%53YNTHETIC"
            plainFirst = "ALPHA-ADDRESS-SYNTHETIC"
            plainSecond = "BETA-ADDRESS-SYNTHETIC"
        repos <- forM [("alpha", first), ("beta", second)] $ \(name, token) -> do
          repo <- newRepo sandbox name
          let path = repoPath repo
              address = "file://owner:" <> token <> "@localhost" <> C.pack (repoRemote repo)
          _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl", C.unpack address]
          write path "a" "modified\n"
          return (path, address)
        B.writeFile (sandboxRoot sandbox </> "two-canaries") (C.unlines
          ["synthetic query: " <> first <> " " <> plainFirst, "synthetic query: " <> second <> " " <> plainSecond])
        installGitWrapper sandbox
          [ "if [ \"$1 $2 $3\" = 'config --get diagnostic.fixture' ]; then"
          , "  cat \"$root/two-canaries\" >&2; exit 9; fi" ]
        acquired <- openGitIn (sandboxRoot sandbox </> "bin/git") (productEnvironment sandbox)
          >>= either (assertFailure . C.unpack) return
        forM_ (zip repos [(plainFirst, first, plainSecond), (plainSecond, second, plainFirst)]) $
          \((path, address), (own, ownEncoded, other)) -> do
            plan <- observe acquired path >>= \facts -> case decide TrackedOnly facts of
              Publish offer -> return offer
              decision -> assertFailure (show decision)
            let scoped = Git.forPlan acquired plan
            result <- Git.git scoped path ["remote", "get-url", "--push", "--all", "--", "origin"]
            Git.machineResponse result @?= Right (ExitSuccess, address <> "\n")
            let projection = Git.complaint result
            assertBool "the exact machine answer has a separately masked diagnostic projection"
              ("file://owner:***@localhost" `B.isInfixOf` projection && not (ownEncoded `B.isInfixOf` projection))
            fault <- Git.askingConfig scoped path ["--get", "diagnostic.fixture"]
            case fault of
              Right _ -> assertFailure "the synthetic config query unexpectedly succeeded"
              Left trouble -> assertBool "only the candidate's known canaries were masked"
                ("synthetic query: *** ***" `B.isInfixOf` trouble && other `B.isInfixOf` trouble
                  && not (own `B.isInfixOf` trouble || ownEncoded `B.isInfixOf` trouble))
  , testCase "publish preview keeps safe query reasons while withholding arbitrary machine values" $
      forM_ ["mirror-tool", "mirror-stderr", "mirror-silent", "mirror-invalid", "mirror-contradiction", "mirror-empty",
        "top-level", "address", "address-invalid", "diff-invalid" :: String] $ \fault ->
        withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "queried"
          let path = repoPath repo
              wrap fields expected output = "if [ \"" ++ fields ++ "\" = '" ++ expected
                ++ "' ]; then printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\"; " ++ output ++ "; fi"
              mirror = wrap "$1 $2 $3 $4" "config --type=bool --get remote.origin.mirror"
              remote = wrap "$1 $2 $3" "remote get-url --"
              (intercept, reasons) = case fault of
                "mirror-tool" -> (mirror "cat ./missing-mirror 2>&1; exit 78", ["cat: ./missing-mirror: No such file or directory"])
                "mirror-stderr" -> (mirror "echo 'error: cannot check mirror' >&2; exit 78", ["error: cannot check mirror"])
                "mirror-silent" -> (mirror "exit 78", ["Git ended with status 78 and said nothing"])
                "mirror-invalid" -> (mirror "echo not-a-mirror-boolean; echo 'error: unable to inspect mirror' >&2; exit 0",
                  ["Git config returned an invalid mirror setting", "stderr | error: unable to inspect mirror"])
                "mirror-contradiction" -> (mirror "echo 'error: unable to check mirror presence' >&2; exit 1",
                  ["Git config exited with status 1 but returned output", "error: unable to check mirror presence"])
                "mirror-empty" -> (mirror "exit 0", ["Git config returned an invalid mirror setting"])
                "top-level" -> (wrap "$1 $2" "rev-parse --show-toplevel" "cat ./missing-root 2>&1; exit 78",
                  ["cat: ./missing-root: No such file or directory"])
                "address" -> (remote "echo 'file://owner:SECRET-ADDRESS@localhost/hidden-raw-address'; echo 'error: unable to locate address' >&2; exit 78",
                  ["git remote get-url exited with status 78", "error: unable to locate address"])
                "address-invalid" -> (remote "echo 'error: missing address fact' >&2; exit 0",
                  ["git remote get-url: no address", "stderr | error: missing address fact"])
                _ -> (wrap "$1 $2 $3" "-c diff.autoRefreshIndex=false diff" "printf ':invalid-raw-preview\\0raw-path\\0'; echo 'error: unable to inspect preview' >&2; exit 0",
                  ["git diff: unexpected record", "stderr | error: unable to inspect preview"])
          write path "a" "modified\n"
          installGitWrapper sandbox [intercept]
          before <- snapshot sandbox path
          withProductWindow 40 120 sandbox [] $ \terminal -> do
            menu terminal
            forgetCalls sandbox
            _ <- ask terminal "refused preview"
            shown <- screen terminal
            assertBool (C.unpack shown) (all (`B.isInfixOf` shown) ("Nothing to publish." : reasons))
            raw <- transcript terminal
            assertBool "machine data reached the preview" $ not (any (`B.isInfixOf` raw)
              ["not-a-mirror-boolean", "SECRET-ADDRESS", "hidden-raw-address", "invalid-raw-preview", "raw-path"])
            send terminal "x" >> menu terminal
            snapshot sandbox path >>= assertUnchanged "index, worktree and refs" before
            publishWrites <$> recordedCalls sandbox >>= (@?= [])
  , testCase "contradictory mirror absence holds confirmed changes before any write" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            flag = sandboxRoot sandbox </> "mirror-fault"
            mirrorArgs = ["config", "--type=bool", "--get", "remote.origin.mirror"]
        _ <- fixtureGit sandbox path ["config", "remote.origin.mirror", "false"]
        write path "a" "modified before revalidation\n"
        installGitWrapper sandbox
          [ "if [ \"$1 $2 $3 $4\" = 'config --type=bool --get remote.origin.mirror' ] && [ -f \"$root/mirror-fault\" ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  echo 'error: mirror presence inspection failed' >&2; exit 1; fi" ]
        before <- snapshot sandbox path
        remoteBefore <- remoteReferences sandbox (repoRemote repo)
        withProductWindow 40 120 sandbox [] $ \terminal -> do
          menu terminal
          _ <- ask terminal "refuse after mirror evidence changes"
          forgetCalls sandbox
          writeFile flag ""
          _ <- confirmed terminal
          settled terminal ["queried | Commit & Push | err"]
          snapshot sandbox path >>= assertUnchanged "index, worktree and refs" before
          remoteReferences sandbox (repoRemote repo) >>= (@?= remoteBefore)
          calls <- recordedCalls sandbox
          length [() | Call from args <- calls, from == path, args == mirrorArgs] @?= 1
          publishWrites calls @?= []
          readDetails terminal ["changed since the preview", "Git config exited with status 1 but returned output",
            "error: mirror presence inspection failed"]
  , testCase "post-commit configuration and inspection failures keep their safe real reasons" $
      forM_ ["tool", "stderr", "partial", "malformed", "contradict-stderr", "contradict-stdout", "contradict-space",
        "foreign-key", "mixed-keys", "empty-success", "inspection" :: String] $ \fault -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "queried"
        let path = repoPath repo
            address = "file://owner:BEGIN-QUERY-%43REDENTIAL-END@localhost" ++ repoRemote repo
            policy = "if [ \"$1 $2 $3\" = 'config -z --get-regexp' ]; then"
            inspection = "if [ \"$1\" = diff-tree ]; then"
            (selector, reply, reasons) = case fault of
              "tool" -> (policy, "cat ./missing-policy 2>&1; exit 78", ["cat: ./missing-policy: No such file or directory"])
              "stderr" -> (policy, "echo 'error: unable to read policy BEGIN-QUERY-CREDENTIAL-END' >&2; exit 78",
                ["error: unable to read policy ***"])
              "partial" -> (policy, "printf 'submodule.recurse\\nfatal: raw-config-value BEGIN-QUERY-CREDENTIAL-END\\n'; echo 'error: partial policy read' >&2; exit 78",
                ["error: partial policy read"])
              "malformed" -> (policy, "printf 'push.recursesubmodules\\nfatal: raw-config-value BEGIN-QUERY-CREDENTIAL-END'; echo 'error: unable to validate policy' >&2; exit 0",
                ["Git config returned incomplete records", "stderr | error: unable to validate policy"])
              "contradict-stderr" -> (policy, "echo 'fatal: cannot establish policy absence BEGIN-QUERY-CREDENTIAL-END' >&2; exit 1",
                ["Git config exited with status 1 but returned output", "stderr | fatal: cannot establish policy absence ***"])
              "contradict-stdout" -> (policy, "echo 'fatal: unexpected policy response'; exit 1",
                ["Git config exited with status 1 but returned output", "stdout | fatal: unexpected policy response"])
              "contradict-space" -> (policy, "printf '%20000s' '' >&2; exit 1",
                ["Git config exited with status 1 but returned output", "output truncated"])
              "foreign-key" -> (policy, "printf 'unrelated.key\\nfalse\\0'; exit 0",
                ["Git config returned invalid submodule policy records", "Unclassified stdout was withheld"])
              "mixed-keys" -> (policy, "printf 'submodule.recurse\\ntrue\\0unrelated.key\\nfalse\\0'; exit 0",
                ["Git config returned invalid submodule policy records", "Unclassified stdout was withheld"])
              "empty-success" -> (policy, "exit 0", ["Git config returned invalid submodule policy records"])
              _ -> (inspection, "printf ':invalid-raw-postcommit\\0raw-path\\0'; echo 'error: unable to inspect commit' >&2; exit 0",
                ["git diff: unexpected record", "stderr | error: unable to inspect commit"])
        _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl", address]
        _ <- fixtureGit sandbox path ["config", "submodule.recurse", "true"]
        write path "a" "modified\n"
        installGitWrapper sandbox
          [ selector
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  " ++ reply ++ "; fi" ]
        headBefore <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
        withProductWindow 40 120 sandbox [] $ \terminal -> do
          menu terminal
          _ <- ask terminal "commit with failure after validation"
          forgetCalls sandbox
          _ <- confirmed terminal
          settled terminal ["queried | Commit & Push | err", "NOT pushed"]
          fixtureGit sandbox path ["rev-parse", "HEAD~1"] >>= (@?= headBefore)
          committed sandbox path >>= (@?= [("a", Modified)])
          fixtureGit sandbox path ["diff", "--cached", "--name-only"] >>= (@?= "")
          fixtureGit sandbox path ["status", "--porcelain"] >>= (@?= "")
          fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)
          calls <- recordedCalls sandbox
          publishWrites calls @?= [["commit", "-a", "-m", "commit with failure after validation"]]
          let selected = if fault == "inspection" then "diff-tree" else "config"
              actual = [args | Call from args@(command : _) <- calls, from == path, command == selected,
                selected == "diff-tree" || take 3 args == ["config", "-z", "--get-regexp"]]
          length actual @?= 1
          readDetails terminal reasons
          assertQueryCanariesHidden terminal
          raw <- transcript terminal
          assertBool "invalid config or inspection data reached the report" $
            not (any (`B.isInfixOf` raw) ["raw-config-value", "invalid-raw-postcommit", "raw-path", "unrelated.key"])
  , testCase "actual submodule policy preserves absent enabled and repeated last settings" $
      forM_ [( [], "no"), (["true"], "check"), (["true", "false"], "no"), (["false", "true"], "check")] $
        \(values, recurse) -> withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "queried"
          let path = repoPath repo
          forM_ values $ \value -> void (fixtureGit sandbox path ["config", "--add", "submodule.recurse", value])
          write path "a" "changed before publishing\n"
          withProductWindow 40 120 sandbox [] $ \terminal -> do
            menu terminal
            _ <- ask terminal "valid submodule policy"
            forgetCalls sandbox
            _ <- confirmed terminal
            assertPublished sandbox repo [("a", Modified)]
            calls <- recordedCalls sandbox
            let writes = publishWrites calls
            sort [operation | operation : _ <- writes] @?= ["commit", "push"]
            [argument | ("push" : args) <- writes, argument <- args, "--recurse-submodules=" `B.isPrefixOf` argument]
              @?= ["--recurse-submodules=" <> recurse]
  , testCase "diagnostic loss after successful push leaves a truthful published outcome" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "pushed"
        let path = repoPath repo
            forceStatus = sandboxRoot sandbox </> "fail-status"
        installGitWrapper sandbox
          [ "if [ \"$1\" = status ] && [ -f \"$root/fail-status\" ]; then"
          , "  echo 'fatal: status competition' >&2; exit 64; fi"
          , "if [ \"$1\" = push ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit \"$?\""
          , "  printf 'second stream after push witness\\n' >&2"
          , "  (" ++ holder ++ ") >/dev/null & echo $! > \"$root/holder.pid\"; exit 0; fi" ]
        forM_ [(50, False), (13, False), (13, True)] $ \(height, debug) -> do
          write path "a" (C.pack ("changed in " ++ show (height, debug) ++ "\n"))
          forgetCalls sandbox
          clearHolder sandbox
          withProductWindow height 80 sandbox ["--debug" | debug] $ \terminal -> withHolderCleanup sandbox $ do
            menu terminal
            _ <- ask terminal "published"
            when (height == 13) (writeFile forceStatus "")
            send terminal "y" >> menu terminal
            if height == 13
              then do
                settled terminal ["pushed | Commit & Push | warn | Published (capture incomplete)",
                  "pushed | Status | err", "status competition"]
                checkRow terminal "pushed" "err"
                ready <- screen terminal
                assertBool (C.unpack ready) (screenLineCount 80 ready <= 13)
              else do
                settled terminal ["pushed | Commit & Push | warn", "Published (capture incomplete)", "and pushed to origin/main"]
                checkRow terminal "pushed" "warn"
            holderLive sandbox
            assertPublished sandbox repo [("a", Modified)]
            calls <- recordedCalls sandbox
            length [() | Call from ("push" : _) <- calls, from == path] @?= 1
            readDetails terminal ["Commit & Push:", "and pushed to origin/main",
              "Push | stderr | second stream after push witness", "Push | stderr | capture incomplete: pipe still open after exit"]
            when (height == 13) (removeFile forceStatus)
  , testCase "incomplete status-one machine reply is not absence" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "status-one"
        write (repoPath repo) "a" "modified\n"
        installGitWrapper sandbox
          [ "if [ \"$1 $2 $3 $4 $5\" = 'rev-parse --verify --quiet --symbolic-full-name MERGE_HEAD' ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  printf 'machine query witness\\n' >&2; (" ++ holder ++ ") & echo $! > \"$root/holder.pid\"; exit 1; fi" ]
        before <- snapshot sandbox (repoPath repo)
        withProduct sandbox [] $ \terminal -> withHolderCleanup sandbox $ do
          menu terminal
          text <- ask terminal "no update allowed"
          assertBool (show text) (any ("machine query witness" `B.isInfixOf`) text
            && "Nothing to publish." `B.isPrefixOf` last text)
          send terminal "y" >> menu terminal
          holderLive sandbox
          snapshot sandbox (repoPath repo) >>= assertUnchanged "repository and remote" before
          calls <- recordedCalls sandbox
          assertBool (show calls) (any (\(Call _ args) -> "MERGE_HEAD" `elem` args) calls)
          publishWrites calls @?= []
  , testCase "operation probes require trustworthy evidence in preview and confirmed revalidation" $
      forM_ [("MERGE_HEAD", "stderr" :: String), ("CHERRY_PICK_HEAD", "stdout"), ("REVERT_HEAD", "held"), ("MERGE_HEAD", "ambiguous")]
        $ \(marker, fault) -> withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "queried"
          let path = repoPath repo
              flag = sandboxRoot sandbox </> "operation-fault"
              query = ["rev-parse", "--verify", "--quiet", "--symbolic-full-name"]
              failed = "Git could not read operation state for " <> C.pack marker
              witness = if fault == "ambiguous" then "error: refname 'MERGE_HEAD' is ambiguous"
                else "fatal: operation state is unreadable"
              reasons = [failed, witness] ++ ["capture incomplete: pipe still open after exit" | fault == "held"]
              enable = if fault == "ambiguous"
                then void (fixtureGit sandbox path ["update-ref", "refs/tags/" ++ marker, "HEAD"])
                else writeFile flag ""
              disable = if fault == "ambiguous"
                then void (fixtureGit sandbox path ["update-ref", "-d", "refs/tags/" ++ marker])
                else removeFile flag
              reply = case fault of
                "stdout" -> "echo 'fatal: operation state is unreadable'; exit 1"
                "held" -> "echo 'fatal: operation state is unreadable' >&2; (" ++ holder
                  ++ ") >/dev/null & echo $! > \"$root/holder.pid\"; exit 1"
                _ -> "echo 'fatal: operation state is unreadable' >&2; exit 1"
              noWrites action = do
                clearHolder sandbox
                enable
                before <- snapshot sandbox path
                remoteBefore <- remoteReferences sandbox (repoRemote repo)
                forgetCalls sandbox
                withHolderCleanup sandbox $ do
                  void action
                  when (fault == "held") (holderLive sandbox)
                  snapshot sandbox path >>= assertUnchanged "operation refusal preserves worktree, index and refs" before
                  remoteReferences sandbox (repoRemote repo) >>= (@?= remoteBefore)
                  calls <- recordedCalls sandbox
                  sort [name | Call from args <- calls, from == path, Just [name] <- [stripOperationQuery args]]
                    @?= ["CHERRY_PICK_HEAD", "MERGE_HEAD", "REVERT_HEAD"]
                  publishWrites calls @?= []
                disable
              stripOperationQuery args = if map C.pack query `isPrefixOf` args then Just (drop 4 args) else Nothing
          _ <- fixtureGit sandbox path ["update-ref", "refs/heads/" ++ marker, "HEAD"]
          write path "a" "modified before operation checks\n"
          installGitWrapper sandbox
            [ "if [ \"$1 $2 $3 $4 $5\" = '" ++ unwords (query ++ [marker]) ++ "' ] && [ -f \"$root/operation-fault\" ]; then"
            , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
            , "  " ++ reply ++ "; fi" ]
          withProductWindow 40 120 sandbox [] $ \terminal -> do
            menu terminal
            noWrites $ do
              refused <- ask terminal "refuse on unreadable operation state"
              assertBool (show refused) (all (\reason -> any (reason `B.isInfixOf`) refused) ("Nothing to publish." : reasons))
              send terminal "x" >> menu terminal
            positive <- ask terminal "confirmed operation recheck must refuse"
            assertBool (show positive) (any ("Will be changed (1):" `B.isInfixOf`) positive)
            noWrites $ do
              _ <- confirmed terminal
              settled terminal ["queried | Commit & Push | err"]
              readDetails terminal ("changed since the preview" : reasons)
              send terminal "d" >> menu terminal
  , testCase "confirmed mixed results survive a failed follow-up status and dismiss independently" $
      withSandbox $ \sandbox -> do
        [good, refused, failing, rejected] <- mapM (newRepo sandbox) ["green", "refused", "failing", "rejected"]
        let repositories = [good, refused, failing, rejected]
        forM_ repositories $ \repo -> write (repoPath repo) "a" "change\n"
        write (repoPath failing) "new" "out of the index after rejection\n"
        writeHook (repoPath failing </> ".git") "pre-commit" ["echo commit-rejected-witness >&2; exit 1"]
        writeHook (repoRemote rejected) "pre-receive" ["echo push-rejected-witness >&2; exit 1"]
        installGitWrapper sandbox
          [ "case $PWD in */green) if [ \"$1\" = status ] && [ -f \"$root/followup-fails\" ]; then"
          , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "echo followup-status-witness >&2; exit 64; fi;; esac" ]
        badBefore <- snapshot sandbox (repoPath failing)
        remoteBefore <- fixtureGit sandbox (repoRemote rejected) ["show-ref"]
        withProduct sandbox [] $ \terminal -> do
          menu terminal
          _ <- ask terminal "four candidates"
          _ <- send terminal "u" >> question terminal
          write (repoPath refused) "late-untracked" "changed since preview\n"
          refusedBefore <- snapshot sandbox (repoPath refused)
          writeFile (sandboxRoot sandbox </> "followup-fails") ""
          forgetCalls sandbox
          _ <- confirmed terminal
          settled terminal ["green | Status | err", "followup-status-witness", "Commit & Push:"]
          assertPublished sandbox good [("a", Modified)]
          committed sandbox (repoPath rejected) >>= (@?= [("a", Modified)])
          fixtureGit sandbox (repoRemote rejected) ["show-ref"] >>= (@?= remoteBefore)
          snapshot sandbox (repoPath refused) >>= assertUnchanged "refused candidate" refusedBefore
          snapshot sandbox (repoPath failing) >>= assertUnchanged "failed commit and rollback" badBefore
          refreshes sandbox >>= (@?= sort (map repoPath repositories))
          send terminal "x" >> menu terminal
          settled terminal ["failing | Commit & Push | err", "rejected | Commit & Push | err", "green | Status | err"]
  , testCase "compact publish reports the incomplete feed stage and its real index effects" $
      forM_ [(False, "none"), (True, "none"), (True, "stderr"), (True, "stdout"),
        (True, "long"), (True, "tool"), (True, "record"), (True, "prefix"), (True, "newline-path"), (True, "unterminated"),
        (True, "malformed" :: String)] $ \(cleanup, readbackFault) ->
        withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "alpha"
          let path = repoPath repo
              files = sort ["many/" ++ show n ++ replicate 225 'a' | n <- [1 .. 1100 :: Int]]
              option = if cleanup then "--force-remove" else "--add"
              statusMarker = sandboxRoot sandbox </> "forced-status-failure"
              unreadable = readbackFault /= "none"
              longOperand = concatMap (('/' :) . replicate 172) ("abcd" :: String)
              (reply, reason) = case readbackFault of
                "stderr" -> ("echo 'error: index-readback-witness BEGIN-QUERY-%43REDENTIAL-END' >&2; exit 67; fi",
                  "stderr | error: index-readback-witness ***")
                "stdout" -> ("echo 'error: index-readback-witness BEGIN-QUERY-CREDENTIAL-END'; exit 67; fi",
                  "stdout | error: index-readback-witness ***")
                "long" -> ("echo 'error: long-index-witness BEGIN-QUERY-CREDENTIAL-END " ++ longOperand ++ ": Permission denied'; exit 67; fi",
                  "stdout | error: long-index-witness ***")
                "tool" -> ("exec cat .git 2>&1; fi", "stdout | cat: .git: Is a directory")
                "record" -> ("printf 'false-index-path\\0error: false-index-note\\n'; exit 67; fi",
                  "stdout | Unclassified stdout was withheld")
                "prefix" -> ("\"$root/bin/real-git\" ls-files -z --cached --stage | head -c 76; exit 67; fi",
                  "stdout | Unclassified stdout was withheld")
                "newline-path" -> ("\"$root/bin/real-git\" ls-files -z --cached --stage | head -c 75; exit 67; fi",
                  "stdout | Unclassified stdout was withheld")
                "unterminated" -> ("printf 'cat: ./missing: No such file or directory'; exit 67; fi",
                  "stdout | Unclassified stdout was withheld")
                _ -> ("printf 'invalid-index-record BEGIN-QUERY-CREDENTIAL-END'; exit 0; fi",
                  "Git ls-files returned incomplete or invalid index data")
          when unreadable $ do
            _ <- fixtureGit sandbox path ["config", "remote.origin.pushurl",
              "file://owner:BEGIN-QUERY-%43REDENTIAL-END@localhost" ++ repoRemote repo]
            return ()
          when (readbackFault == "prefix") $ do
            write path "0notes/file exists locally-suffix" "unchanged tracked fixture\n"
            commitAll sandbox path "tracked before rollback"
            originalListing <- fixtureGit sandbox path ["ls-files", "-z", "--cached"]
            B.take 26 originalListing @?= "0notes/file exists locally"
          when (readbackFault == "newline-path") $ do
            _ <- fixtureGit sandbox path ["mv", "--", "a", "z-a"]
            _ <- fixtureGit sandbox path ["mv", "--", "b", "z-b"]
            write path "error: index unavailable\n-suffix" "unchanged tracked fixture\n"
            commitAll sandbox path "tracked before rollback"
            originalListing <- fixtureGit sandbox path ["ls-files", "-z", "--cached"]
            B.take 25 originalListing @?= "error: index unavailable\n"
            framed <- fixtureGit sandbox path ["ls-files", "-z", "--cached", "--stage"]
            B.take 25 (B.drop 1 (B.dropWhile (/= 9) framed)) @?= "error: index unavailable\n"
          write path (if readbackFault == "newline-path" then "z-a" else "a") "change\n"
          forM_ ("alpha" : files) $ \name -> write path name ""
          writeHook (path </> ".git") "pre-commit"
            ["echo precommit-refusal >&2; echo review-the-title >&2; exit 1"]
          installGitWrapper sandbox $
            [ "if [ \"$1 $2 $3 $4\" = 'update-index " ++ option ++ " -z --stdin' ]; then"
            , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
            , "  dd bs=1 count=6 2>/dev/null | \"$root/bin/real-git\" update-index " ++ option ++ " -z --stdin || exit \"$?\""
            , "  : > \"$root/prefix-applied\"; echo index-feed-witness >&2; exit 0; fi"
            , "if [ \"$1\" = status ] && [ -f \"$root/forced-status-failure\" ]; then"
            , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\"; echo 'fatal: status competition' >&2; exit 64; fi"
            ] ++ if unreadable then
              [ "if [ \"$1 $2 $3 $4\" = 'ls-files -z --cached --stage' ] && [ -f \"$root/prefix-applied\" ]; then"
              , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
              , reply
              ] else []
          headBefore <- fixtureGit sandbox path ["rev-parse", "HEAD"]
          remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
          withProductWindow 13 80 sandbox [] $ \terminal -> do
            menu terminal
            _ <- ask terminal "title preserved"
            _ <- send terminal "u" >> question terminal
            writeFile statusMarker ""
            send terminal "y" >> menu terminal
            let phase = if cleanup then "Incomplete cleanup feed" else "Incomplete add feed"
                state | unreadable = "1101 may be staged"
                      | cleanup   = "1100 still staged"
                      | otherwise = "1 still staged"
            settled terminal ["alpha | Commit & Push | err | " <> phase <> " | " <> state,
              "alpha | Status | err", "status competition", "(D)etails"]
            frame <- screen terminal
            assertBool (C.unpack frame) (not ("review-the-title" `B.isInfixOf` frame))
            doesFileExist (sandboxRoot sandbox </> "prefix-applied") >>= (@?= True)
            staged <- fixtureGit sandbox path ["diff", "--cached", "--name-only", "-z"]
            filter (not . B.null) (B.split 0 staged) @?= map C.pack (if cleanup then files else ["alpha"])
            fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= headBefore)
            fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)
            calls <- recordedCalls sandbox
            sort (publishWrites calls) @?= sort (["update-index", "--add", "-z", "--stdin"] :
              (if cleanup then [["commit", "-a", "-m", "title preserved"], ["update-index", "--force-remove", "-z", "--stdin"]] else []))
            when unreadable $
              length [() | Call from ["ls-files", "-z", "--cached", "--stage"] <- calls, from == path] @?= 1
            -- The old 13-row view gave four content rows per page.
            -- Keep the same evidence budgets as the controls wrap.
            (total, firstPage) <- viewPage terminal "d" "Details" 1
            let capacity = max 1 (length firstPage)
                through count = min total ((count + capacity - 1) `div` capacity)
                pageBody number = do
                  (count, body) <- viewPage terminal "n" "Details" number
                  count @?= total
                  return body
            pages <- mapM pageBody [2 .. through 12]
            let shown = firstPage ++ concat pages
                evidence = B.intercalate "\n" (take 12 shown)
            assertBool (C.unpack evidence) ("Commit & Push:" `B.isInfixOf` evidence && "index-feed-witness" `B.isInfixOf` evidence)
            when cleanup $ assertBool (C.unpack evidence) (all (`B.isInfixOf` evidence) ["precommit-refusal", "review-the-title"])
            when unreadable $ do
              assertBool (C.unpack evidence) (("Index readback (git ls-files): " <> reason) `B.isInfixOf` B.concat (C.lines evidence))
              when (readbackFault == "long") $ do
                following <- mapM pageBody [through 12 + 1 .. through 24]
                let observed = B.concat (take 24 (shown ++ concat following))
                assertBool (C.unpack observed) ("Permission denied" `B.isInfixOf` observed)
              assertQueryCanariesHidden terminal
              raw <- transcript terminal
              assertBool "machine index contents reached the terminal" $
                not (any (`B.isInfixOf` raw) ["invalid-index-record", "false-index-path", "false-index-note", "said nothing",
                  "0notes/file exists locally", "error: index unavailable", "cat: ./missing: No such file or directory"])
  , testCase "partial index cleanup is reported and never retried" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "cleanup-prefix"
        let path = repoPath repo
            remainder = sort ["many/" ++ show n ++ replicate 225 'a' | n <- [1 .. 4200 :: Int]]
        forM_ ("alpha" : remainder) $ \name -> write path name ""
        writeHook (path </> ".git") "pre-commit" ["echo rejected-before-cleanup >&2; exit 1"]
        installGitWrapper sandbox
          [ "if [ \"$1 $2 $3 $4\" = 'update-index --force-remove -z --stdin' ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  dd bs=1 count=6 2>/dev/null | \"$root/bin/real-git\" update-index --force-remove -z --stdin"
          , "  exit \"$?\"; fi" ]
        how <- openGitIn (sandboxRoot sandbox </> "bin/git") (productEnvironment sandbox)
          >>= either (assertFailure . C.unpack) return
        facts <- observe how path
        plan <- case decide WithUntracked facts of
          Publish offer -> return offer
          other -> assertFailure (show other)
        expectedHead <- fixtureGit sandbox path ["rev-parse", "HEAD"]
        expectedRemote <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
        forgetCalls sandbox
        outcome <- PublishRun.publish how WithUntracked "commit is refused" path plan
        case outcome of
          IncompleteIndexInput (Just (NotCommitted why [])) _ (Staged affected) -> do
            assertBool (C.unpack why) ("rejected-before-cleanup" `B.isInfixOf` why)
            affected @?= map C.pack remainder
          other -> assertFailure (show other)
        staged <- fixtureGit sandbox path ["diff", "--cached", "--name-only", "-z"]
        filter (not . B.null) (B.split 0 staged) @?= map C.pack remainder
        fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= expectedHead)
        fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= expectedRemote)
        calls <- recordedCalls sandbox
        length (filter (== ["update-index", "--force-remove", "-z", "--stdin"]) (publishWrites calls)) @?= 1
        assertBool (show calls) (not (any (elem "push") (publishWrites calls)))
  , testCase "known secret fragments and unknown authorities stay masked at both stream retention cuts" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "masked"
        let path = repoPath repo
            secret = "BEGIN-CREDENTIAL-END"
        _ <- fixtureGit sandbox path
          ["config", "remote.origin.pushurl", "file://owner:" ++ secret ++ "@localhost" ++ repoRemote repo]
        write path "a" "modified\n"
        let secretBytes = C.pack secret
            padding size = B.take size (B.concat (replicate (size `div` 12 + 1) " safe bytes\n"))
            channel name =
              let front = "head marker " <> name <> "\nfile://owner:UNKNOWN-AUTHORITY@localhost/path\n"
                  frontFill = padding (4091 - B.length front)
                  tailMarker = "tail marker " <> name <> "\n"
              in front <> frontFill <> " " <> secretBytes <> "\n"
                 <> padding 18000 <> "\nfatal: middle marker " <> name <> " " <> secretBytes <> "\n"
                 <> "file://owner:UNKNOWN-AUTHORITY@localhost/path\n"
                 <> " " <> secretBytes <> "\n" <> tailMarker
                 <> padding (8184 - 1 - B.length tailMarker)
        forM_ ["stdout", "stderr"] $ \channelName -> do
          let bytes = channel channelName
              crosses cut = any (\position -> position < cut && cut < position + B.length secretBytes)
                [offset | offset <- [cut - B.length secretBytes .. cut]
                 , secretBytes `B.isPrefixOf` B.drop offset bytes]
          assertBool "the prefix cut intersects the unredacted secret" (crosses 4096)
          assertBool "the tail cut intersects the unredacted secret" (crosses (B.length bytes - 8192))
          B.writeFile (sandboxRoot sandbox </> C.unpack channelName) bytes
        installGitWrapper sandbox
          [ "if [ \"$1\" = commit ]; then"
          , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
          , "  cat \"$root/stdout\" & cat \"$root/stderr\" >&2 & wait; exit 1; fi" ]
        before <- snapshot sandbox path
        forM_ [[], ["--debug"]] $ \arguments -> withProduct sandbox arguments $ \terminal -> do
          menu terminal
          _ <- ask terminal "never pushed"
          send terminal "y" >> menu terminal
          settled terminal ["masked | Commit & Push | err"]
          readDetails terminal ["stdout | head marker stdout", "stdout | tail marker stdout", "stdout | file://owner:***@localhost/path"
            , "stdout | fatal: middle marker stdout ***"
            , "stderr | head marker stderr", "stderr | tail marker stderr", "stderr | file://owner:***@localhost/path"
            , "stderr | fatal: middle marker stderr ***", "output truncated"]
          everything <- transcript terminal
          assertBool "sensitive bytes reached the terminal" $
            not (any (`B.isInfixOf` everything) ["BEGIN-CRED", "ENTIAL-END", "UNKNOWN-AUTHORITY"])
          snapshot sandbox path >>= assertUnchanged "index, worktree and refs" before
          calls <- recordedCalls sandbox
          assertBool (show calls) (any (\(Call _ args) -> args == ["commit", "-a", "-m", "never pushed"]) calls)
  ]
  where
    queryCutMessage prefixLength encoded decoded =
      let headMarker = "warning: query opening witness\n"
          tailMarker = "warning: query ending witness\n"
          safeBytes size = B.take size (B.concat (replicate (size `div` 12 + 1) " safe bytes\n"))
      in headMarker <> safeBytes (4083 - prefixLength - B.length headMarker) <> " " <> encoded
          <> "\n" <> safeBytes 18000 <> "\nfatal: query middle witness " <> encoded <> " " <> decoded
          <> "\n " <> decoded <> "\n" <> tailMarker <> safeBytes (8184 - 1 - B.length tailMarker)
    tokenCrosses cut token bytes = any
      (\offset -> offset < cut && cut < offset + B.length token && token `B.isPrefixOf` B.drop offset bytes)
      [max 0 (cut - B.length token) .. cut]
    assertQueryCanariesHidden terminal = do
      raw <- transcript terminal
      assertBool "confirmed query canary fragments reached the raw terminal" $
        not (any (`B.isInfixOf` raw) ["BEGIN-QUERY-", "%43REDENTIAL", "TIAL-END"])
    holder = ": > \"$root/holder-started\"; n=0;"
      ++ " while [ ! -f \"$root/release-holder\" ] && [ \"$n\" -lt 600 ]; do n=$((n+1)); sleep 0.02; done;"
      ++ " : > \"$root/holder-finished\""
    clearHolder sandbox = forM_ ["holder-started", "holder-finished", "holder.pid", "release-holder"] $ \name -> do
      let path = sandboxRoot sandbox </> name
      there <- doesFileExist path
      when there (removeFile path)
    withHolderCleanup sandbox action = do
      let settleHolder = do
            writeFile (sandboxRoot sandbox </> "release-holder") ""
            started <- doesFileExist (sandboxRoot sandbox </> "holder.pid")
            when started $ void $
              eventually "the fixture holder to finish" (appeared (sandboxRoot sandbox </> "holder-finished"))
      answer <- action `onException` void (try settleHolder :: IO (Either SomeException ()))
      settleHolder
      return answer
    holderLive sandbox = do
      started <- doesFileExist (sandboxRoot sandbox </> "holder-started")
      finished <- doesFileExist (sandboxRoot sandbox </> "holder-finished")
      assertBool "the holder must still be running at the dashboard" (started && not finished)
      pid <- read <$> readFile (sandboxRoot sandbox </> "holder.pid")
      signalProcess nullSignal pid
    incompleteAdd keepReadEnd interruptFeed = withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "short-feed"
      let path = repoPath repo
      write path "alpha" "only this is added\n"
      forM_ [1 .. 4200 :: Int] $ \n ->
        write path ("remaining/" ++ show n ++ replicate 225 'a') ""
      installGitWrapper sandbox $
        [ "if [ \"$1 $2 $3 $4\" = 'update-index --add -z --stdin' ]; then"
        , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
        , "  dd bs=1 count=6 2>/dev/null | \"$root/bin/real-git\" update-index --add -z --stdin || exit \"$?\""
        , "  : > \"$root/prefix-applied\""
        ] ++
        [ "  exec 3<&0; (" ++ holder ++ ") <&3 >/dev/null 2>&1 & echo $! > \"$root/holder.pid\"" | keepReadEnd ] ++
        [ "  exec sleep 15" | interruptFeed ] ++ [ "  exit 0; fi" ]
      headBefore <- fixtureGit sandbox path ["rev-parse", "HEAD"]
      remoteBefore <- fixtureGit sandbox (repoRemote repo) ["show-ref"]
      let start = if interruptFeed then underShell sandbox else withProduct sandbox []
      start $ \terminal -> withHolderCleanup sandbox $ do
        menu terminal
        _ <- ask terminal "must not commit a prefix"
        _ <- send terminal "u" >> question terminal
        if interruptFeed then do
          send terminal "y"
          _ <- eventually "the prefix to be applied" (appeared (sandboxRoot sandbox </> "prefix-applied"))
          interrupt terminal
          waitFor terminal "[back in the shell]"
        else do
          _ <- confirmed terminal
          settled terminal ["short-feed | Commit & Push | err", "incomplete index input", "affected paths still staged: alpha"]
        when keepReadEnd (holderLive sandbox)
        doesFileExist (sandboxRoot sandbox </> "prefix-applied") >>= (@?= True)
        fixtureGit sandbox path ["diff", "--cached", "--name-only"] >>= (@?= "alpha")
        fixtureGit sandbox path ["rev-parse", "HEAD"] >>= (@?= headBefore)
        fixtureGit sandbox (repoRemote repo) ["show-ref"] >>= (@?= remoteBefore)
        calls <- recordedCalls sandbox
        publishWrites calls @?= [["update-index", "--add", "-z", "--stdin"]]

publishWrites :: [Call] -> [[ByteString]]
publishWrites calls = [args | Call _ args@(name : _) <- calls, name `elem` ["update-index", "commit", "push"]]
