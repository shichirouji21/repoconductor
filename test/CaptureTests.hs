{-# LANGUAGE OverloadedStrings #-}

module CaptureTests (captureTests, captureHost, isolationWorker) where

import Capture
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (asyncThreadId, AsyncCancelled(..), cancel, mapConcurrently, mapConcurrently_, wait, waitCatch, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar, tryReadMVar)
import Control.Exception (ErrorCall, IOException, bracket, finally, fromException, mask_, onException, try)
import Control.Monad (filterM, forM_, unless, void, when)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Dashboard as Dashboard
import Data.Either (isLeft)
import Data.List (isInfixOf, isPrefixOf, nub)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import qualified Exclusions as X
import GHC.Conc (BlockReason(BlockedOnMVar), ThreadStatus(ThreadBlocked), threadStatus)
import GHC.Clock (getMonotonicTime)
import Publish.Git (beforeMutation, complaint, gitAction, guardedBy, openGitIn, readbackComplaint)
import Publish.Text (Charset(Utf8))
import Sandbox (Repo(..), Sandbox(..), endedByRelease, eventually, fixtureGit, fixtureProcess, home, scanRoot, holdCommand, newRepo, productEnvironment,
                recordedCalls, releaseCommand, stillHeld, waitHeld, withSandbox)
import System.Directory (doesFileExist, emptyPermissions, listDirectory, removeFile, setOwnerExecutable, setOwnerReadable, setPermissions)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Info (os)
import System.IO (hFlush, stdin, stderr, stdout)
import System.Posix.IO (FdOption(CloseOnExec), OpenMode(ReadOnly, ReadWrite), closeFd, createPipe, defaultFileFlags, dupTo, openFd, queryFdOption, setFdOption, stdInput)
import System.Posix.Resource
import System.Posix.Process (getParentProcessID)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Signals (Handler(Ignore), installHandler, nullSignal, sigCHLD, sigHUP, sigKILL, sigTERM, signalProcess, signalProcessGroup)
import System.Posix.Terminal (getTerminalAttributes, getTerminalName)
import System.Posix.Types (Fd(..), ProcessID)
import System.Process (CreateProcess(..), ProcessHandle, createProcess, getPid, proc, waitForProcess)
import System.Timeout (timeout)
import Terminal (Terminal, interrupt, onTerminal, transcript, waitExit, waitFor)
import Test.Tasty
import Test.Tasty.HUnit

captureTests :: TestTree
captureTests = testGroup "capture"
  [ testCase "a fixture starting while stdout is unmarked cannot hold it open" $ fixtureOverlap 2
  , testCase "a fixture starting while stderr is unmarked cannot hold it open" $ fixtureOverlap 3
  , testCase "a program that cannot start is told apart from a place that is gone" $
      withSandbox $ \sandbox -> do
        let file = sandboxRoot sandbox </> "not-executable"
            started program place = capture (Feed "") Diagnostics (fixtureCommand sandbox program []) { cwd = Just (sandboxRoot sandbox </> place) }
        writeFile file "#!/bin/sh\n"
        forM_ ["repoconductor-has-no-such-program", file] $ \program ->
          started program "" >>= (@?= NoProgram "not found or not executable on PATH")
        -- A file of no known format, and a start that fails for a reason that says nothing about the program.
        writeFile file "\DEL\DEL no program"
        setPermissions file (setOwnerReadable True (setOwnerExecutable True emptyPermissions))
        unknown <- started file ""
        case unknown of
          Exited (ExitFailure _) _ | os == "linux" -> return ()  -- glibc's execvpe gives such a file to /bin/sh
          _ -> unknown @?= NoProgram "not a program that this system can run"
        -- A program for a PowerPC Mac: only the beginning of one, which is all that macOS reads before it refuses.
        when (os == "darwin") $ do
          let foreigner = sandboxRoot sandbox </> "for-another-processor"
          B.writeFile foreigner (B.pack ([0xCF, 0xFA, 0xED, 0xFE, 0x12, 0, 0, 1, 0, 0, 0, 0, 2] ++ replicate 4083 0))
          setPermissions foreigner (setOwnerReadable True (setOwnerExecutable True emptyPermissions))
          refused <- started foreigner ""  -- macOS 26 says the first; another version may give the other number
          assertBool (show refused) (refused `elem` map NoProgram ["the system reports: Bad CPU type in executable", "not a program that this system can run"])
        let small = (fixtureCommand sandbox "/bin/echo" []) { cwd = Just (sandboxRoot sandbox) }
        capture (Feed "") Diagnostics small { env = Just [("LARGE", replicate 5000000 'x')] }
          >>= (@?= NoProgram "the system reports: Argument list too long")
        answer <- started "/bin/sh" "gone"
        case answer of
          LaunchFailed _ -> return ()
          _ -> assertFailure ("a directory that is gone: " ++ show answer)
  , testCase "concurrent floods drain both streams and retain causes and fast-exit tails" $
      withSandbox $ \sandbox -> do
        let flood = "head -c 100000 /dev/zero | tr '\\000' x; printf '\\n'"
            script = unlines
              [ "emit() { printf '%s\\n' \"$1\"; " ++ flood ++ "; printf '%s\\n' \"$2\"; "
                  ++ flood ++ "; printf '%s\\n' \"$3\"; }"
              , "emit stdout-start 'CONFLICT (content): merge this' stdout-tail &"
              , "emit stderr-start 'fatal: remote refused this' stderr-tail >&2 &"
              , "wait"
              , "exit 29"
              ]
        command <- within "both streams" (runShell sandbox Diagnostics script)
        output <- expectExit (ExitFailure 29) command
        checkFlood "stdout-start" "stdout-tail" "CONFLICT (content): merge this" (capturedOut output)
        checkFlood "stderr-start" "stderr-tail" "fatal: remote refused this" (capturedErr output)
        completeStdout output @?= Nothing
  , testCase "bounded sampling puts real causes ahead of older and newer progress" $
      withSandbox $ \sandbox -> do
        let outCause = "CONFLICT (content): merging alpha"
            errCause = "CONFLICT (modify/delete): merging beta"
            outSamples = [outCause, "error: refusing to merge " <> B.replicate 650 120 <> " ending detail",
              "\ESC[31msync: phase 1: Permission denied while checking caf\xc3\xa9\ESC[0m",
              "warning: local metadata is stale", "warning: check local state", "nothing to commit, working tree clean"]
            errSamples = ["warning: incoming state is old", "warning: outstanding check",
              "worker: cache: No such file or directory", "fatal: remote rejected this request",
              " ! [rejected] main -> main (non-fast-forward)", errCause]
            updates first = ["! update step " <> C.pack (show n) | n <- [first .. first + 12 :: Int]]
            fill name samples = C.unlines ([name <> "-start", B.replicate 19000 122]
              ++ updates 0 ++ samples ++ updates 13 ++ [B.replicate 20000 122, name <> "-tail"])
        B.writeFile (sandboxRoot sandbox </> "output") (fill "stdout" outSamples)
        B.writeFile (sandboxRoot sandbox </> "diagnostics") (fill "stderr" errSamples)
        command <- within "sample both floods" (runShell sandbox Diagnostics
          "cat output & cat diagnostics >&2 & wait; exit 29")
        output <- expectExit (ExitFailure 29) command
        let check name cause expected captured = do
              checkFlood (name <> "-start") (name <> "-tail") cause captured
              streamImportant captured @?= map sampledLine expected
              map B.length (streamPieces captured) @?= [4096, 8192]
        check "stdout" outCause outSamples (capturedOut output)
        check "stderr" errCause errSamples (capturedErr output)
        let report = complaint command
        forM_ [("stdout", outCause, "stdout-tail"), ("stderr", errCause, "stderr-tail")] $ \(source, cause, endMarker) -> do
          let section = snd (B.breakSubstring (source <> " | ") report)
              afterCause = snd (B.breakSubstring cause section)
          assertBool (C.unpack source) (not (B.null section) && endMarker `B.isInfixOf` afterCause)
        assertBool "the report discloses truncation" ("output truncated" `B.isInfixOf` report)
  , testCase "long diagnostic samples preserve bounded ends and final unterminated reasons" $
      withSandbox $ \sandbox -> do
        let label = "worker: phase 6: "
            heading = label <> B.replicate (255 - B.length label) 120 <> "\xc3"
            operand = heading <> "\xa9" <> B.replicate 24000 120 <> ": "
            cause = "No such file or directory"
            long = operand <> cause
            impostor = "permission" <> B.replicate 20000 120 <> " denied\n"
            fit = "worker: phase 6: " <> B.replicate 700 120 <> ": " <> cause
            prefix = "stdout before\n"
        B.writeFile (sandboxRoot sandbox </> "long-operand") operand
        B.writeFile (sandboxRoot sandbox </> "impostor") impostor
        B.writeFile (sandboxRoot sandbox </> "fits") fit
        command <- within "unterminated reason spanning writes" (runShell sandbox MachineStdout
          "printf 'stdout before\\n'; cat long-operand; printf 'No such file'; sleep 0.02; printf ' or directory'; cat impostor >&2; exit 29")
        outcome <- expectExit (ExitFailure 29) command
        let output = capturedOut outcome
            diagnostics = capturedErr outcome
        completeStdout outcome @?= Just (prefix <> long)
        streamEnd output @?= Complete
        streamTruncated output @?= True
        streamImportant diagnostics @?= []
        streamImportant output @?= [sampledLine long]
        map B.length (streamImportant output) @?= [512]
        assertBool "retained the original leading partial UTF-8 byte" (heading `B.isPrefixOf` sampledLine long)
        assertBool "retained the complete final reason in the bounded sample" (cause `B.isSuffixOf` sampledLine long)
        let rendered = Dashboard.commandReport Utf8 "Manual" command
        assertBool "the sampled byte is escaped on the screen" $ any ("\\xc3 [line middle omitted]" `isInfixOf`) (Dashboard.detail rendered)
        fitResult <- within "a complete long line" (runShell sandbox Diagnostics "cat fits; exit 29")
        let full = Dashboard.commandReport Utf8 "Manual" fitResult
        Dashboard.detail full @?= ["Exited with status 29", "stdout | " ++ C.unpack fit]
        length (Dashboard.explanations full) @?= 1
        assertBool "no artificial row in a complete publication complaint" (not ("line middle omitted" `B.isInfixOf` complaint fitResult))
  , testCase "failed machine readback preserves only recognizable stdout diagnostic lines" $
      withSandbox $ \sandbox -> do
        let prefix = B.replicate 20000 120
            dataOnly = "unclassified-output: unrelated colon\nchecked input/output errorless state\n"
              <> prefix <> ": fatal: false-sample-boundary\n"
            safe = C.unlines ["fatal: genuine diagnostic", "warning: independent warning",
              "cat: ./missing: No such file or directory", "worker: resource temporarily unavailable",
              "tool: input/output error", "mkdir: file exists", "worker: invalid argument"]
            rejected = ":100644 100644 synthetic-index-raw\nfatal: false-record-witness\n"
        B.writeFile (sandboxRoot sandbox </> "labelled-stdout") (dataOnly <> safe)
        B.writeFile (sandboxRoot sandbox </> "index-stdout") rejected
        good <- within "settled diagnostic readback"
          (runShell sandbox MachineStdout "cat labelled-stdout; echo 'actual stderr' >&2; exit 42")
        let projected = readbackComplaint PathReadback good
        assertBool "the original stdout labels and stderr survived" $ all (`B.isInfixOf` projected)
          [ "stdout | fatal: genuine diagnostic\nwarning: independent warning\ncat: ./missing: No such file or directory"
          , "worker: resource temporarily unavailable", "tool: input/output error", "mkdir: file exists"
          , "worker: invalid argument", "stderr | actual stderr" ]
        assertBool "ordinary output and a split line did not become diagnostics" $
          not (any (`B.isInfixOf` projected) ["unclassified-output", "false-sample-boundary", "errorless"])
        raw <- within "raw diff-style reply" (runShell sandbox MachineStdout "cat index-stdout; exit 42")
        readbackComplaint PathReadback raw @?= "stdout | Unclassified stdout was withheld"
  , testCase "ref-line diagnostics require genuine ASCII separators in retained pieces" $
      withSandbox $ \sandbox -> do
        let rawName = "connection" <> B.singleton 160 <> "refused"
            utf8Name = "connection" <> B.pack [215, 160] <> "refused"
            noAscii = "fatal:" <> B.singleton 160 <> B.replicate 720 120 <> "nonseparator-tail"
            leadingTab = "warning:\t" <> B.replicate 720 121 <> "tab-in-source"
            endingSpace = "warning:" <> B.singleton 160 <> B.replicate 720 122 <> " space-in-source"
            raw = C.unlines [rawName, utf8Name, "Connection refused", B.replicate 18000 113,
              noAscii, leadingTab, endingSpace, B.replicate 17000 113]
        B.writeFile (sandboxRoot sandbox </> "ref-stdout") raw
        result <- within "retained ref diagnostics" (runShell sandbox MachineStdout
          "cat ref-stdout; echo 'fatal: independent stderr witness' >&2; exit 42")
        output <- expectExit (ExitFailure 42) result
        completeStdout output @?= Just raw
        let saved = streamImportant (capturedOut output)
            report = readbackComplaint RefLines result
        assertBool "all three long lines really supplied bounded samples" $
          all ((`elem` saved) . sampledLine) [noAscii, leadingTab, endingSpace]
        assertBool (C.unpack report) (all (`B.isInfixOf` report)
          ["stdout | Connection refused", sampledLine leadingTab, sampledLine endingSpace,
           "output truncated", "stderr | fatal: independent stderr witness"])
        assertBool "high bytes and generated sample gap cannot serve as ASCII separators" $
          not (any (`B.isInfixOf` report) [rawName, utf8Name, "nonseparator-tail"])
  , testCase "readback diagnostics use genuine complete edges and ordered middle samples" $
      withSandbox $ \sandbox -> do
        let literal = "fatal: long edge with caf\xc3\xa9 [line middle omitted] " <> B.replicate 680 97 <> " Permission denied"
            repeated = "warning: an actual repeated line"
            crossing = "error: crosses the prefix cut " <> B.replicate 6000 98 <> " first ending"
            middle = "fatal: " <> B.replicate 700 32 <> "genuine middle diagnostic with its own ending"
            conventional = "worker: phase 6: " <> B.replicate 700 99 <> ": Connection refused"
            tailLong = "error: complete long tail " <> B.replicate 700 100 <> " third ending"
            tailBoundaryWitness = "fatal: tail-boundary witness"
            finalLine = "warning: final unterminated line"
            tailEnd = C.unlines [tailLong, repeated] <> finalLine
            tailStart = tailBoundaryWitness <> "\n"
            fill = B.replicate (8192 - B.length tailStart - B.length tailEnd - 1) 122 <> "\n"
            original = C.unlines [literal, repeated, crossing, middle, conventional]
            short = C.unlines (literal : replicate 8 repeated) <> finalLine
            path = sandboxRoot sandbox </> "retained-readback"
            collect = within "ordered readback" (runShell sandbox MachineStdout "cat retained-readback; exit 42")
        B.writeFile path short
        uncut <- collect
        C.lines (readbackComplaint CountReadback uncut) @?= ("stdout | " <> literal) : replicate 8 repeated ++ [finalLine]
        C.lines (readbackComplaint PathReadback uncut) @?= ("stdout | " <> literal) : replicate 8 repeated
        forM_ [False, True] $ \atBoundary -> do
          let gap = B.replicate 20000 120 <> if atBoundary then "\n" else ""
              raw = original <> gap <> tailStart <> fill <> tailEnd
              expected = ["stdout | " <> literal, repeated, sampledLine crossing, sampledLine middle, sampledLine conventional]
                ++ [tailBoundaryWitness | atBoundary] ++ [tailLong, repeated, finalLine, "output truncated"]
          B.writeFile path raw
          cut <- collect
          C.lines (readbackComplaint CountReadback cut) @?= expected
          C.lines (readbackComplaint PathReadback cut) @?= filter (/= finalLine) expected
  , testCase "path readbacks require authentic diagnostic line endings and context" $
      withSandbox $ \sandbox -> do
        let path = sandboxRoot sandbox </> "format-readback"
            toolLine = "cat: long/" <> B.replicate 700 120 <> ": Permission denied"
            complete = C.unlines ["Permission denied", "0notes/file exists locally", "fatal: genuine warning", toolLine]
            machinePrefix = "0notes/file exists locally"
            collect = within "path readback framing" (runShell sandbox MachineStdout "cat format-readback; exit 67")
        B.writeFile path (complete <> "fatal: unterminated path")
        response <- collect
        C.lines (readbackComplaint PathReadback response) @?= ["stdout | Permission denied", "fatal: genuine warning", toolLine]
        B.writeFile path machinePrefix
        fragment <- collect
        readbackComplaint PathReadback fragment @?= "stdout | Unclassified stdout was withheld"
        readbackComplaint CountReadback fragment @?= "stdout | Unclassified stdout was withheld"
  , testCase "a middle diagnostic survives an identical substring in an edge line" $
      withSandbox $ \sandbox -> do
        let actual = "fatal: independent retained failure"
            outer = "other stream text contains " <> actual <> " but is not that line"
            fill = B.replicate 16000 122
        B.writeFile (sandboxRoot sandbox </> "overlapping-text") (C.unlines [outer, fill, actual, fill])
        command <- within "middle diagnosis collision" (runShell sandbox Diagnostics "cat overlapping-text; exit 1")
        output <- expectExit (ExitFailure 1) command
        map sampleText (streamExtraSamples (capturedOut output)) @?= [actual]
        let projected = Dashboard.commandReport Utf8 "Pull" command
        assertBool "Details kept the independent occurrence" $
          ("stdout | " ++ C.unpack actual) `elem` Dashboard.detail projected
        assertBool "the publication complaint kept the independent line" $
          actual `elem` C.lines (complaint command)
  , testCase "complete machine stdout exceeds the diagnostic budget" $
      withSandbox $ \sandbox -> do
        let bytes = 40000
        output <- expectExit ExitSuccess =<< within "machine stdout"
          (runShell sandbox MachineStdout ("head -c " ++ show bytes ++ " /dev/zero; printf '\\nend'"))
        completeStdout output @?= Just (B.replicate bytes 0 <> "\nend")
        streamTruncated (capturedOut output) @?= True
        streamEnd (capturedOut output) @?= Complete
  , testCase "pipes reaching EOF first do not settle a live child" $
      withSandbox $ \sandbox -> do
        let script = unlines
              [ "printf 'before close\\n'"
              , "exec 1>&- 2>&-"
              , ": > closed"
              , awaitRelease
              , "exit 30"
              ]
        withAsync (runShell sandbox Diagnostics script) $ \job -> do
          waitForFile sandbox "closed"
          state <- timeout (2 * drainGrace) (wait job)
          case state of
            Nothing -> return ()
            Just _ -> assertFailure "capture returned before the direct child exited"
          writeFile (sandboxRoot sandbox </> "release") ""
          output <- expectExit (ExitFailure 30) =<< within "child exit after EOF" (wait job)
          streamEnd (capturedOut output) @?= Complete
          streamPieces (capturedOut output) @?= ["before close\n"]
  , testCase "silent holder does not delay direct exit or supply complete data" $
      withSandbox $ \sandbox -> heldPipe sandbox False
  , testCase "continuing writer does not extend the drain deadline" $
      withSandbox $ \sandbox -> heldPipe sandbox True
  , testCase "ordinary cancellation gives the owned child bounded time for cleanup" $
      forM_ [False, True] $ \responsive -> withSandbox $ \sandbox -> do
        let root = sandboxRoot sandbox
            cleanup = if responsive then "; sleep .35; rm needs-cleanup; : > cleaned; exit 0" else ""
            script = "trap ': > received-termination" ++ cleanup ++ "' TERM; "
              ++ "echo $$ > child.pid; : > needs-cleanup; : > ready; while :; do sleep .02; done"
            input = if responsive then TerminalInput else Feed ""
        withAsync (capture input Diagnostics (fixtureCommand sandbox "/bin/sh" ["-c", script])) $ \job -> do
          waitForFile sandbox "ready"
          pid <- read . C.unpack <$> B.readFile (root </> "child.pid")
          _ <- within "bounded ordinary cancellation" (cancel job)
          doesFileExist (root </> "received-termination") >>= (@?= True)
          doesFileExist (root </> "cleaned") >>= (@?= responsive)
          doesFileExist (root </> "needs-cleanup") >>= (@?= not responsive)
          alive <- try (signalProcess nullSignal pid) :: IO (Either IOException ())
          assertBool "the direct child was reaped" (isLeft alive)
  , testCase "a successful exit leaves a passive Git pipe holder to finish" $
      withSandbox (writerAfterExit OrdinaryExit)
  , testCase "a failed exit waits for the writer it left behind" $
      withSandbox (writerAfterExit FailedSettles)
  , testCase "an exited writer cannot write even before it is reaped" $
      withSandbox writerExitProof
  , testCase "a failed exit with a writer that stays is not settled, and the writer is left alone" $
      withSandbox (writerAfterExit FailedStays)
  , testCase "a writer that stays without holding a pipe is not settled either" $
      withSandbox (writerAfterExit FailedSilent)
  , testCase "cancelling while a failed exit is observed retires the writer" $
      withSandbox (writerAfterExit CancelLook)
  , testCase "cancelled at any moment, a launch leaves nobody behind" $
      withSandbox cancelledLaunches
  , testCase "a failed query waits for nobody" $
      withSandbox (writerAfterExit FailedQuery)
  , testCase "the group of an ended child is listed by state, whatever its members are called" $
      withSandbox groupListing
  , testCase "cancelling Git retires a writer after its responsive leader exits" $
      withSandbox (writerAfterExit CancelCapture)
  , testCase "a TERM handler can still write to both pipes while cleaning up" $
      withSandbox (writerAfterExit ReportCleanup)
  , testCase "a TERM handler can drain a blocked feed and flood both diagnostic pipes" $
      withSandbox (writerAfterExit FloodCleanup)
  , testCase "a failed output consumer retires the writer and preserves the cause" $
      withSandbox $ \sandbox -> do
        let root = sandboxRoot sandbox
            script = unlines
              [ "trap 'echo stopping >&2 && : > cleaned; exit 67' TERM"
              , ": > entered; printf data"
              , awaitRelease
              , "exit 98" ]
            command = fixtureCommand sandbox "/bin/sh" ["-c", script]
            consume = capture (Feed "") (error "output consumer failed") command
        flip finally (writeFile (root </> "release") "") $ do
          result <- within "failed output consumer" (try consume :: IO (Either ErrorCall CommandResult))
          doesFileExist (root </> "entered") >>= (@?= True)
          doesFileExist (root </> "cleaned") >>= (@?= True)
          case result of
            Left why -> assertBool (show why) ("output consumer failed" `isInfixOf` show why)
            Right _ -> assertFailure "did not propagate the failed consumer"
  , testCase "a leader waiting silently can retire before its writer" $
      withSandbox (writerAfterExit SilentCleanup)
  , testCase "interruption during the drain leaves a passive Git pipe holder alone" $
      withSandbox (writerAfterExit CancelDrain)
  , testCase "a signal to Git alone retires its writer and remains a child failure" $
      withSandbox (writerAfterExit ChildSignal)
  , testCase "a private feed works even with the caller's stdin closed" $
      withSandbox $ \sandbox -> onCaptureTerminal sandbox "closed-input" $ \terminal -> do
        waitFor terminal "private feed delivered"
        waitExit terminal >>= (@?= ExitSuccess)
  , testCase "tty descriptors at and above a lowered limit prevent isolated launches" $
      withSandbox $ \sandbox -> onCaptureTerminal sandbox "high" $ \terminal -> do
        waitFor terminal "high descriptors checked"
        waitExit terminal >>= (@?= ExitSuccess)
  , testCaseInfo "a terminal under any number is kept from a child, whatever the limit says" $
      withSandbox $ \sandbox -> onCaptureTerminal sandbox "limits" $ \terminal -> do
        waitFor terminal "limits checked"
        waitExit terminal >>= (@?= ExitSuccess)
        said <- map C.unpack . C.lines . C.filter (/= '\r') <$> transcript terminal
        filter ("wrong " `isPrefixOf`) said @?= []
        return (unlines (filter ("limit " `isPrefixOf`) said))
  , testCase "no child gets the pipe of another launch, which is still being prepared" $
      withSandbox $ \sandbox -> onCaptureTerminal sandbox "pipes" $ \terminal -> do
        waitFor terminal "pipes checked"
        waitExit terminal >>= (@?= ExitSuccess)
        said <- C.lines . C.filter (/= '\r') <$> transcript terminal
        filter ("child of the other launch" `B.isPrefixOf`) said @?= ["child of the other launch: done"]
        filter ("child of " `B.isPrefixOf`) said @?=
          ["child of the detector: foreign done", "child of the other launch: done", "child of the held launch: done", "child of the next launch: done"]
  , testCase "a launch that had to wait asks for permission when its turn comes" $ withSandbox $ \sandbox -> do
      repo <- newRepo sandbox "repo"
      allowed <- newIORef True
      asked <- newIORef (0 :: Int)
      let check = modifyIORef' asked (+ 1) >> readIORef allowed >>= \now -> return (if now then Right () else Left "changed while it waited")
      ready <- openGitIn (sandboxRoot sandbox </> "bin/git") (productEnvironment sandbox) >>= either (assertFailure . C.unpack) return
      forM_ [guardedBy check, beforeMutation check] $ \bind -> do
        writeIORef allowed True
        before <- readIORef asked
        old <- length <$> recordedCalls sandbox
        inside <- newEmptyMVar
        release <- newEmptyMVar
        let holding = unstaged { permission = Right () <$ (putMVar inside () >> takeMVar release) }
            waiting = gitAction (bind ready) (repoPath repo) ["update-ref", "refs/heads/late", "HEAD"] ""
        withAsync (captureStaged holding [] (Feed "") Diagnostics (fixtureCommand sandbox "/bin/sh" ["-c", "exit 0"])) $ \slow -> do
          within "the first launch" (takeMVar inside)
          withAsync waiting $ \late -> do
            -- Long enough for the second one to have asked already, if it did so before it waits.
            threadDelay 300000
            writeIORef allowed False
            putMVar release ()
            _ <- expectExit ExitSuccess =<< within "the first launch" (wait slow)
            within "the second launch" (wait late) >>= (@?= LaunchFailed "changed while it waited")
        now <- readIORef asked
        now - before @?= 1
        length <$> recordedCalls sandbox >>= (@?= old)
        writeIORef allowed True
        _ <- expectExit ExitSuccess =<< within "the next launch" waiting
        void (fixtureGit sandbox (repoPath repo) ["update-ref", "-d", "refs/heads/late"])
  , testCase "Manual checks a newly created exclusion after waiting for the launch lock" $ withSandbox $ \box -> do
      let rule = home box </> "future"
          directory = scanRoot box
          marker = directory </> "ran"
          command = (fixtureCommand box "/bin/sh" ["-c", "pwd > ran"]) { cwd = Just directory }
      rules <- X.validate [rule]
      inside <- newEmptyMVar
      release <- newEmptyMVar
      let hold = unstaged { permission = Right () <$ (putMVar inside () >> takeMVar release) }
          launch = captureManual (X.permit rules directory) command
      X.permit rules directory >>= (@?= Right ())
      withAsync (captureStaged hold [] (Feed "") Diagnostics (fixtureCommand box "/bin/sh" ["-c", ":"])) $ \slow -> do
        within "the held launch" (takeMVar inside)
        withAsync launch $ \late -> do
          within "Manual waiting behind it" $ eventually "launch lock" $ do
            state <- threadStatus (asyncThreadId late)
            return (if state == ThreadBlocked BlockedOnMVar then Just () else Nothing)
          createSymbolicLink directory rule
          putMVar release ()
          void (expectExit ExitSuccess =<< within "the held launch" (wait slow))
          within "the refused launch" (wait late) >>= (@?= LaunchFailed X.refusal)
      doesFileExist marker >>= (@?= False)
      removeFile rule
      void (expectExit ExitSuccess =<< within "the allowed launch" launch)
      readFile marker >>= (@?= directory ++ "\n")
  , testCase "a cancelled or failed launch lets the next one start" $ withSandbox $ \sandbox -> do
      let next = expectExit ExitSuccess =<< within "the next launch" (runShell sandbox Diagnostics "exit 0")
          stuck stages = do
            inside <- newEmptyMVar
            withAsync (captureStaged (stages (putMVar inside () >> threadDelay 20000000)) [] (Feed "") Diagnostics
                        (fixtureCommand sandbox "/bin/sh" ["-c", ": > started"])) $ \launch -> do
              within "the held launch" (takeMVar inside)
              within "the end of it" (cancel launch)
            void next
      stuck (\hold -> unstaged { permission = Right () <$ hold })
      stuck (\hold -> unstaged { unmarked = hold })
      doesFileExist (sandboxRoot sandbox </> "started") >>= (@?= False)
      failed <- within "no program" (capture (Feed "") Diagnostics (fixtureCommand sandbox (sandboxRoot sandbox </> "missing") []))
      case failed of { NoProgram _ -> return (); _ -> assertFailure (show failed) }
      void next
      -- One that waits can be cancelled as well, and does not take its turn later.
      inside <- newEmptyMVar
      release <- newEmptyMVar
      withAsync (captureStaged unstaged { permission = Right () <$ (putMVar inside () >> takeMVar release) } [] (Feed "") Diagnostics
                  (fixtureCommand sandbox "/bin/sh" ["-c", "exit 0"])) $ \slow -> do
        within "the first launch" (takeMVar inside)
        withAsync (runShell sandbox Diagnostics ": > never") $ \late -> threadDelay 100000 >> within "the end of the second" (cancel late)
        putMVar release ()
        void (expectExit ExitSuccess =<< within "the first launch" (wait slow))
      void next
      doesFileExist (sandboxRoot sandbox </> "never") >>= (@?= False)
  , testCase "an automatic child reaper prevents launch" $
      withSandbox $ \sandbox -> onCaptureTerminal sandbox "auto-reap" $ \terminal -> do
        waitFor terminal "launch refused"
        waitExit terminal >>= (@?= ExitSuccess)
        doesFileExist (sandboxRoot sandbox </> "unowned") >>= (@?= False)
  , testCase "a failed Git launch discloses no argument and leaves the next feed usable" $
      withSandbox $ \sandbox -> do
        let run path args = within "private feed" $
              capture (Feed "payload") MachineStdout (fixtureCommand sandbox path args)
        refused <- run (sandboxRoot sandbox </> "synthetic-address") ["synthetic-option"]
        case refused of
          NoProgram reason -> assertBool reason (not (null reason) && not ("synthetic" `isInfixOf` reason))
          _ -> assertFailure "did not report the missing executable as a launch failure"
        output <- expectExit ExitSuccess =<< run "/bin/sh" ["-c", "cat"]
        inputStatus output @?= Fed
        completeStdout output @?= Just "payload"
  , testCase "launch errors are distinct from silent nonzero exits" $
      withSandbox $ \sandbox -> do
        let missing = sandboxRoot sandbox </> "missing-program"
        failed <- within "missing launch" $ capture IsolatedInput Diagnostics (fixtureCommand sandbox missing [])
        case failed of
          LaunchFailed reason -> assertBool reason ("missing-program" `isInfixOf` reason)
          _ -> assertFailure ("expected invocation error, got " ++ show failed)
        output <- expectExit (ExitFailure 7) =<< within "silent exit" (runShell sandbox Diagnostics "exit 7")
        streamPieces (capturedOut output) @?= []
        streamPieces (capturedErr output) @?= []
  , testCase "new session has EOF, no controlling terminal and no inherited tty fd" $
      withSandbox $ \sandbox -> onCaptureTerminal sandbox "isolation" $ \terminal -> do
        waitFor terminal "isolated: ExitSuccess; stdout=EOF, no tty, no extra fd; stderr=separate"
        waitExit terminal >>= (@?= ExitSuccess)
  , testCase "Ctrl-C retires the active isolated process group" $
      withSandbox $ \sandbox -> do
        let cleanup = do
              writeFile (sandboxRoot sandbox </> "release") ""
              recorded <- doesFileExist (sandboxRoot sandbox </> "child-pids")
              when recorded (readPids sandbox >>= waitGone)
        flip finally cleanup $ onCaptureTerminal sandbox "interrupt" $ \terminal -> do
          waitFor terminal "capture host"
          waitForFile sandbox "child-pids"
          ids <- within "both owned processes recorded" (readPids sandbox)
          mapM_ (\pid -> do
            alive <- exists pid
            assertBool "the isolated process must be live before the interrupt" alive) ids
          interrupt terminal
          status <- waitExit terminal
          assertBool ("expected SIGINT or its exit status: " ++ show status) $
            status `elem` [ExitFailure (-2), ExitFailure 130]
          waitGone ids
  ]

data Ending = OrdinaryExit | FailedSettles | FailedStays | FailedSilent | CancelLook | FailedQuery | CancelCapture | ReportCleanup | FloodCleanup | SilentCleanup | CancelDrain | ChildSignal
  deriving Eq

-- A real writer ignores TERM and records the change of parent while still
-- alive. In the control it holds both pipes through normal exit and *does*
-- write after capture returns. The same release after cancellation must be
-- harmless. Waiting for the writer to go makes this a check on late effects.
writerAfterExit :: Ending -> Sandbox -> Assertion
writerAfterExit ending sandbox = do
  self <- getExecutablePath
  watch <- newEmptyMVar
  let root = sandboxRoot sandbox
      release = writeFile (root </> "release") ""
      settle = do
        release
        recorded <- doesFileExist (root </> "child-pids")
        when recorded (readPids sandbox >>= waitGone)
      report = case ending of
        ReportCleanup -> "echo closing >&2 || exit 81; echo done || exit 82; : > both-delivered; "
        FloodCleanup -> "head -c 1000000 /dev/zero >&2 & err=$!; head -c 1000000 /dev/zero || exit 81; "
          ++ "wait \"$err\" || exit 82; cat > suffix || exit 83; : > both-delivered; "
        _ -> ""
      payload = if ending == FloodCleanup then B.replicate 2000000 65 else B.empty
      script = unlines
        [ "trap - PIPE"
        , "trap ': > term-received; " ++ report ++ "sleep .2; : > cleaned; exit 67' TERM"
        , "if test \"$3\" = flood; then dd bs=1 count=6 of=prefix 2>/dev/null || exit 83; fi"
        , "if test \"$2\" = silent; then \"$1\" --capture-host writer +RTS -N1 -RTS >/dev/null 2>&1 &"
        , "else \"$1\" --capture-host writer +RTS -N1 -RTS & fi"
        , "printf '%s %s\\n' \"$$\" \"$!\" > child-pids.tmp && mv child-pids.tmp child-pids"
        , "if test \"$2\" = wait; then wait; exit 99; fi"
        , "count=0"
        , "while [ ! -f finish ] && [ ! -f release ] && [ \"$count\" -lt 400 ]; do count=$((count+1)); sleep .02; done"
        , "test -f finish || exit 98"
        , "if test \"$2\" = signal; then kill -KILL \"$$\"; fi"
        , "if test \"$2\" = succeed; then exit 0; fi"
        , "exit 67" ]
      mode = case ending of
        OrdinaryExit -> "succeed"
        FailedSilent -> "silent"
        ChildSignal -> "signal"
        SilentCleanup -> "wait"
        ReportCleanup -> "wait"
        FloodCleanup -> "wait"
        _ -> "exit"
      command = fixtureCommand sandbox "/bin/sh" ["-c", script, "sh", self, mode, if ending == FloodCleanup then "flood" else ""]
      kept = if ending == FailedQuery then MachineStdout else Diagnostics
      stays = ending `elem` [FailedStays, FailedSilent]
      -- Observe in the capture thread, before handing its result to a waiter
      -- that could run much later. Keep the watch until that thread has ended.
      collect = do
        outcome <- try (capture (Feed payload) kept command)
        when (ending == FailedSettles) $
          tryReadMVar watch >>= maybe (assertFailure "writer watch missing") assertExited
        return outcome
      closeWatch = tryReadMVar watch >>= mapM_ (closeFd . fst)
  flip finally (settle `finally` closeWatch) $ withAsync collect $ \job -> do
    mapM_ (waitForFile sandbox) ["child-pids", "writer-ready"]
    ids@[leader, writer] <- readPids sandbox
    mapM_ (\pid -> exists pid >>= assertBool "participant must be live") ids
    let interruptJob = do
          within "cancel capture" (cancel job)
          interrupted <- waitCatch job
          case interrupted of
            Left why | Just AsyncCancelled <- fromException why -> return ()
            _ -> assertFailure ("expected caller cancellation, got " ++ show interrupted)
    case ending of
      _ | ending `elem` [CancelCapture, ReportCleanup, FloodCleanup, SilentCleanup] -> do
        when (ending == FloodCleanup) (B.readFile (root </> "prefix") >>= (@?= B.take 6 payload))
        interruptJob
        assertBool "the leader never entered its TERM trap" =<< doesFileExist (root </> "term-received")
        when (ending `elem` [ReportCleanup, FloodCleanup]) $
          assertBool "the TERM trap could not report cleanup to both pipes" =<< doesFileExist (root </> "both-delivered")
        when (ending == FloodCleanup) $ do
          suffix <- B.readFile (root </> "suffix")
          B.length suffix @?= B.length payload - 6
          assertBool "the remainder of the feed was changed" (suffix == B.drop 6 payload)
        doesFileExist (root </> "cleaned") >>= (@?= True)
      CancelDrain -> do
        writeFile (root </> "finish") ""
        waitGone [leader]
        interruptJob
      CancelLook -> do
        writeFile (root </> "finish") ""
        waitForFile sandbox "writer-outlived-leader"
        interruptJob
        doesFileExist (root </> "term-received") >>= (@?= False)
      _ | stays -> do
        writeFile (root </> "finish") ""
        begun <- getMonotonicTime
        outcome <- within "an unsettled exit" (wait job)
        ended <- getMonotonicTime
        assertBool ("not the agreed time: " ++ show (ended - begun)) (ended - begun >= 2 && ended - begun < 4)
        case outcome of
          Left (LostChild _ (Just result)) -> void (expectExit (ExitFailure 67) result)
          other -> assertFailure ("taken for settled: " ++ show other)
        exists writer >>= assertBool "the writer was stopped"
      FailedSettles -> do
        assertBool "the writer must be distinct from the leader" (writer /= leader)
        mask_ $ openWatch writer leader >>= putMVar watch
        writeFile (root </> "finish") ""
        waitForFile sandbox "writer-outlived-leader"
        release
        outcome <- within "settlement after the writer" (wait job)
        doesFileExist (root </> "late-write") >>= (@?= True)
        void (expectExit (ExitFailure 67) =<< settledResult outcome)
      _ -> do
        writeFile (root </> "finish") ""
        begun <- getMonotonicTime
        commandResult <- within "direct child settlement" (wait job) >>= settledResult
        ended <- getMonotonicTime
        case ending of
          FailedQuery -> do
            void (expectExit (ExitFailure 67) commandResult)
            assertBool "a query waited for a process that cannot write" (ended - begun < 1.5)
          OrdinaryExit -> do
            output <- expectExit ExitSuccess commandResult
            streamEnd (capturedOut output) @?= PipeStillOpen
          _ -> void $ expectExit (ExitFailure (negate (fromIntegral sigKILL))) commandResult
    exists leader >>= (@?= False)
    waitForFile sandbox "writer-outlived-leader"
    release
    waitGone ids
    let expected = ending `elem` [OrdinaryExit, CancelDrain, FailedSettles, FailedStays, FailedSilent, FailedQuery]
    doesFileExist (root </> "late-write") >>= (@?= expected)
  where
    settledResult :: Either LostChild CommandResult -> IO CommandResult
    settledResult = either (assertFailure . show) return

foreign import ccall unsafe "watch_writer" watchWriter :: CInt -> CInt -> IO Fd
foreign import ccall unsafe "writer_exited" writerExited :: Fd -> CInt -> IO CInt

openWatch :: ProcessID -> ProcessID -> IO (Fd, CInt)
openWatch writer group = mask_ $ do
  let pid = fromIntegral writer
  fd <- watchWriter pid (fromIntegral group)
  when (fd < 0) (assertFailure "cannot register a writer exit watch (pidfd_open or EVFILT_PROC)")
  (writerExited fd pid >>= (@?= 0)) `onException` closeFd fd
  return (fd, pid)

assertExited :: (Fd, CInt) -> Assertion
assertExited (fd, pid) = do
  state <- writerExited fd pid
  case state of
    1 -> return ()
    0 -> assertFailure "writer still live at settlement"
    _ -> assertFailure "cannot establish writer exit"

-- Keep a child waitable so the system cannot recycle its number.
writerExitProof :: Sandbox -> Assertion
writerExitProof sandbox = bracket start finish $ \child -> do
  pid <- getPid child >>= maybe (assertFailure "no writer") return
  let watching = bracket (openWatch pid pid) (closeFd . fst)
      refused reason action = do
        verdict <- try action
        case verdict of
          Left (HUnitFailure _ message) -> message @?= reason
          Right () -> assertFailure ("expected refusal: " ++ reason)
  watchWriter (fromIntegral pid) (fromIntegral pid + 1) >>= (@?= -1)
  refused "cannot establish writer exit" (assertExited (-1, fromIntegral pid))
  watching $ \unreaped -> watching $ \reaped -> do
    refused "writer still live at settlement" (assertExited unreaped)
    release
    eventually "the writer to exit without a consuming wait" $ do
      status <- groupOthers (fromIntegral pid)
      return (if status == 0 then Just () else Nothing)
    exists pid >>= (@?= True)
    assertExited unreaped
    waitForProcess child >>= (@?= ExitFailure 67)
    assertExited reaped
  where
    release = writeFile (sandboxRoot sandbox </> "go") ""
    start = do
      let script = "n=0; while [ ! -f go ]; do n=$((n+1)); [ $n -lt 400 ] || exit 98; sleep .01; done; exit 67"
      (_, _, _, child) <- createProcess (fixtureCommand sandbox "/bin/sh" ["-c", script])
        { new_session = True, close_fds = True }
      return child
    finish child = release `finally` waitForProcess child

-- | Each lane looks for the moment at which the launch happens: a little earlier after a child that had started, later
-- after one that had not. So most of the cancellations fall around the launch and the record of it. Whatever was
-- started has written its number, and has to be gone when the cancellation returns.
cancelledLaunches :: Sandbox -> Assertion
cancelledLaunches sandbox = do
  let root = sandboxRoot sandbox
      lanes = [1 .. 8 :: Int]
      rounds = 5 :: Int
      search _ 0 _ _ = return []
      search lane left moment step = do
        started <- one (show lane ++ "-" ++ show left) moment
        (started :) <$> search lane (left - 1) (max 0 (if started then moment - step else moment + 2 * step)) (max 500 (step `div` 2))
      one name moment = do
        let record = root </> "started-" ++ name
            late = root </> "late-" ++ name
            script = "trap '' TERM; echo $$ > " ++ record ++ "; ( trap '' TERM; sleep 4; : > " ++ late ++ " ) & sleep 4; : > " ++ late
        withAsync (capture (Feed "") Diagnostics (fixtureCommand sandbox "/bin/sh" ["-c", script])) $ \job -> do
          threadDelay moment
          within "cancel a launch" (cancel job)
          doesFileExist record
  outcomes <- concat <$> mapConcurrently (\lane -> search lane rounds (3000 * lane) 4000) lanes
  let ran = length (filter id outcomes)
  assertBool ("the moments miss one side: " ++ show ran ++ " of " ++ show (length outcomes)) (ran >= 5 && ran < length outcomes)
  -- Their own time to write is over by now if one had been missed.
  threadDelay 3000000
  written <- filter ("late-" `isInfixOf`) <$> listDirectory root
  written @?= []

-- Feed creates stdin first, then stdout and stderr. Launch the fixture
-- through its normal Git path while the chosen pipe can still be inherited.
-- The recorder holds it until after the other command's capture has ended.
fixtureOverlap :: Int -> Assertion
fixtureOverlap pair = withSandbox $ \sandbox -> do
  path <- repoPath <$> newRepo sandbox "repo"
  expected <- fixtureGit sandbox path ["rev-parse", "HEAD"]
  let recorder = sandboxRoot sandbox </> "bin" </> "git"
      fixture = sandbox { realGit = recorder }
      query = (fixtureCommand sandbox recorder ["rev-parse", "HEAD"]) { cwd = Just path }
  holdCommand sandbox "status"
  start <- newEmptyMVar
  count <- newIORef (0 :: Int)
  let overlap = do
        modifyIORef' count (+ 1)
        current <- readIORef count
        when (current == pair) $ do
          putMVar start True
          waitHeld sandbox "status" 1 >>= (@?= [path])
      compete = do
        requested <- readMVar start
        when requested $ fixtureGit fixture path ["status", "--porcelain"] >>= (@?= "")
      release task = do
        void (tryPutMVar start False)
        releaseCommand sandbox "status"
        within "the released fixture" (wait task)
  withAsync compete $ \task -> flip finally (release task) $ do
    result <- within "capture with a live fixture" $
      captureStaged unstaged { unmarked = overlap } [] (Feed "") MachineStdout query
    stillHeld sandbox "status"
    output <- expectExit ExitSuccess result
    inputStatus output @?= Fed
    streamEnd (capturedOut output) @?= Complete
    streamEnd (capturedErr output) @?= Complete
    completeStdout output @?= Just (expected <> "\n")
  endedByRelease sandbox "status"

foreign import ccall "repoconductor_group_others" groupOthers :: CInt -> IO CInt

-- | One child in its own group that this test alone waits for. The member has a name that looks like the fields of a
-- process that is dead, and it is stopped, which is not the same as gone.
groupListing :: Sandbox -> Assertion
groupListing sandbox = do
  let root = sandboxRoot sandbox
      name = "a) Z 1 1"
      launch body = do
        (_, _, _, child) <- createProcess (fixtureProcess "/bin/sh" ["-c", body])
          { cwd = Just root, env = Just (productEnvironment sandbox), new_session = True }
        return child
      number :: ProcessHandle -> IO CInt
      number child = getPid child >>= maybe (assertFailure "no child") (return . fromIntegral)
      answers what child wanted = eventually what $ do
        found <- number child >>= groupOthers
        return (if found == wanted then Just () else Nothing)
  createSymbolicLink "/bin/sleep" (root </> name)
  alone <- launch "while [ ! -f go ]; do sleep .02; done; exit 3"
  number alone >>= groupOthers >>= (@?= -1)
  writeFile (root </> "go") ""
  answers "a child that ended alone" alone 0
  gone <- number alone
  waitForProcess alone >>= (@?= ExitFailure 3)
  groupOthers gone >>= (@?= -1)
  crowd <- launch ("\"./" ++ name ++ "\" 20 & kill -STOP $!; echo $! > member; exit 3")
  flip finally (waitForProcess crowd) $ do
    answers "a stopped member" crowd 1
    -- The leader is not waited for yet, so the group is still this test's own.
    number crowd >>= signalProcessGroup sigKILL . fromIntegral
    answers "nobody but the ended child" crowd 0
  forM_ [-1, 0, 1] $ \nobody -> groupOthers nobody >>= (@?= -1)

runShell :: Sandbox -> StdoutMode -> String -> IO CommandResult
runShell sandbox mode script = capture IsolatedInput mode (fixtureCommand sandbox "/bin/sh" ["-c", script])

fixtureCommand :: Sandbox -> FilePath -> [String] -> CreateProcess
fixtureCommand sandbox executable arguments = (proc executable arguments)
  { cwd = Just (sandboxRoot sandbox), env = Just (productEnvironment sandbox) }

within :: String -> IO a -> IO a
within label action = do
  answer <- timeout 4000000 action
  maybe (assertFailure ("timed out: " ++ label)) return answer

expectExit :: ExitCode -> CommandResult -> IO Captured
expectExit expected command = case command of
  LaunchFailed reason -> assertFailure reason
  NoProgram reason -> assertFailure reason
  Exited code output -> (code @?= expected) >> return output

sampledLine :: B.ByteString -> B.ByteString
sampledLine bytes
  | B.length bytes <= 512 = bytes
  | otherwise = B.take 256 bytes <> gap <> B.takeEnd (256 - B.length gap) bytes
  where gap = " [line middle omitted] "

checkFlood :: B.ByteString -> B.ByteString -> B.ByteString -> Stream -> Assertion
checkFlood start tailMarker cause output = do
  streamEnd output @?= Complete
  streamTruncated output @?= True
  assertBool "retained the beginning" (any (B.isPrefixOf start) (streamPieces output))
  assertBool "retained the fast-exit tail" (any (B.isSuffixOf (tailMarker <> "\n")) (streamPieces output))
  assertBool "retained the cause from between floods" (cause `elem` streamImportant output)
  assertBool "retained only the byte budget" $
    sum (map B.length (streamPieces output ++ streamImportant output)) <= retainedBytes

awaitRelease :: String
awaitRelease = "count=0; while [ ! -f release ] && [ \"$count\" -lt 400 ]; do count=$((count+1)); sleep 0.02; done"

heldPipe :: Sandbox -> Bool -> Assertion
heldPipe sandbox writer = do
  let script = unlines
        [ "(trap '' PIPE; exec 3>&2; : > holder-started;"
          ++ (if writer then " printf 'still writing\\n' >&2;" else "")
          ++ " " ++ holderLoop ++ "; : > holder-finished) &"
        , "while [ ! -f holder-started ]; do sleep 0.02; done"
        , "printf 'direct stdout\\n'; printf 'direct stderr\\n' >&2; exit 27"
        ]
      holderLoop
        | writer = "count=0; while [ ! -f release ] && [ \"$count\" -lt 400 ]; do "
            ++ "printf 'still writing\\n' >&3 2>/dev/null; count=$((count+1)); sleep 0.02; done"
        | otherwise = awaitRelease
      settle = do
        writeFile (sandboxRoot sandbox </> "release") ""
        started <- doesFileExist (sandboxRoot sandbox </> "holder-started")
        when started (waitForFile sandbox "holder-finished")
  flip finally settle $ do
    start <- getMonotonicTime
    output <- expectExit (ExitFailure 27) =<< within "held diagnostic pipes" (runShell sandbox MachineStdout script)
    elapsed <- subtract start <$> getMonotonicTime
    assertBool ("held pipes delayed return: " ++ show elapsed) (elapsed < 3)
    premature <- doesFileExist (sandboxRoot sandbox </> "holder-finished")
    assertBool "the holder must still be waiting on its own release" (not premature)
    streamEnd (capturedOut output) @?= PipeStillOpen
    streamEnd (capturedErr output) @?= PipeStillOpen
    streamPieces (capturedOut output) @?= ["direct stdout\n"]
    assertBool "direct stderr before deadline" (any (B.isInfixOf "direct stderr") (streamPieces (capturedErr output)))
    when writer $ assertBool "writer continued writing after inheriting the pipe" $
      length (filter (== "still writing") (concatMap C.lines (streamPieces (capturedErr output)))) >= 2
    completeStdout output @?= Nothing

onCaptureTerminal :: Sandbox -> String -> (Terminal -> IO a) -> IO a
onCaptureTerminal sandbox mode action = do
  self <- getExecutablePath
  onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) self ["--capture-host", mode] action

foreign import ccall unsafe "socketpair" socketPair :: CInt -> CInt -> CInt -> Ptr CInt -> IO CInt
foreign import ccall unsafe "socket" socketAlone :: CInt -> CInt -> CInt -> IO CInt

captureHost :: String -> IO ()
captureHost "isolation" = do
  self <- getExecutablePath
  terminal <- getTerminalName stdInput
  bracket (openFd terminal ReadWrite defaultFileFlags) closeFd $ \extra@(Fd number) -> do
    setFdOption extra CloseOnExec False
    cloexec <- queryFdOption extra CloseOnExec
    opened <- getTerminalName extra
    unless (not cloexec && opened == terminal) (fail "the extra terminal descriptor is not inheritable")
    let launch mode = proc self ["--capture-isolation-worker", mode, show number, terminal]
    positive <- capture TerminalInput Diagnostics (launch "inherited")
    checkOutput positive "extra terminal inherited\n" "positive stderr\n"
    private <- capture (Feed "") Diagnostics (launch "isolated")
    checkOutput private "EOF, no tty, no extra fd\n" "separate\n"
    output <- capture IsolatedInput Diagnostics (launch "isolated")
    checkOutput output "EOF, no tty, no extra fd\n" "separate\n"
    putStrLn "isolated: ExitSuccess; stdout=EOF, no tty, no extra fd; stderr=separate"
  where
    checkOutput result expectedOut expectedErr = case result of
      Exited ExitSuccess streams
        | Stream [out] _ False Complete _ True <- capturedOut streams
        , Stream [err] _ False Complete _ True <- capturedErr streams
        , out == expectedOut, err == expectedErr -> return ()
      _ -> fail ("isolation fixture capture " ++ show result)
captureHost "interrupt" = do
  putStrLn "capture host"
  let command = unlines
        [ "(" ++ awaitRelease ++ ") &"
        , "printf '%s %s\\n' \"$$\" \"$!\" > child-pids.tmp && mv child-pids.tmp child-pids"
        , "wait"
        ]
  resultOfCommand <- capture IsolatedInput Diagnostics (proc "/bin/sh" ["-c", command])
  print resultOfCommand
captureHost "high" = do
  -- In this dedicated host only, create high descriptors before lowering
  -- the limit. The terminal witness must work on an inheriting launch.
  limits <- getResourceLimit ResourceOpenFiles
  let descriptors = [Fd 128, Fd 180]
      run mode = capture mode Diagnostics (proc "/bin/sh" ["-c","test ! -t 128 && test ! -t 180"])
      safe mode = void (expectExit ExitSuccess =<< run mode)
      denied mode = run mode >>= \result -> case result of
        LaunchFailed why | "Cannot isolate inherited terminal descriptors" `isPrefixOf` why -> return ()
        _ -> fail ("not refused: " ++ show result)
      cleanup = setResourceLimit ResourceOpenFiles limits >> mapM_ closeFd descriptors
  forM_ descriptors $ \fd -> do
    existing <- tryIO (queryFdOption fd CloseOnExec)
    unless (isLeft existing) (fail "test descriptor already in use")
    void $ dupTo stdInput fd
    setFdOption fd CloseOnExec False
  flip finally cleanup $ do
    setResourceLimit ResourceOpenFiles limits { softLimit = ResourceLimit 128 }
    void (expectExit (ExitFailure 1) =<< run TerminalInput)
    forM_ descriptors $ \fd -> do
      denied (Feed "")
      denied IsolatedInput
      setFdOption fd CloseOnExec True
    forM_ [1..4::Int] $ \_ -> mapConcurrently_ safe [Feed "", IsolatedInput, Feed "", IsolatedInput]
  safe (Feed "")
  putStrLn "high descriptors checked"
captureHost "limits" = do
  -- Every limit is set in this process only. A system need not accept those that no int can hold. What was accepted is
  -- said, because nothing has been shown for the others.
  before <- getResourceLimit ResourceOpenFiles
  let set value = setResourceLimit ResourceOpenFiles before { softLimit = value }
      spots = [130,159,160,300] :: [CInt]
      seen mode = do
        result <- capture mode Diagnostics (proc "/bin/sh" ["-c", unwords ["test -t " ++ show n ++ " && printf '" ++ show n ++ " ';" | n <- spots] ++ " echo done"])
        case result of
          LaunchFailed why | "Cannot isolate inherited terminal descriptors" `isPrefixOf` why -> return Nothing
          _ -> Just . C.words . C.concat . streamPieces . capturedOut <$> expectExit ExitSuccess result
      both label expected = forM_ [Feed "", IsolatedInput] $ \mode -> seen mode >>= \found -> unless (found == expected) $
        putStrLn ("wrong " ++ label ++ ": " ++ maybe "refused" (unwords . map C.unpack) found)
      with source marked n = bracket (dupTo source (Fd n) >> setFdOption (Fd n) CloseOnExec marked) (const (closeFd (Fd n))) . const
      clear = Just ["done"]
      -- Numbers below a limit that holds are closed in the child. For any other limit nothing is known to be closed.
      check name value cutoff = do
        -- High numbers have to be taken before the limit falls below them.
        file <- openFd "/dev/null" ReadWrite defaultFileFlags
        plain <- openFd "/bin/sh" ReadOnly defaultFileFlags
        folder <- openFd "/" ReadOnly defaultFileFlags
        (reader, writer) <- createPipe
        (one, two) <- allocaArray 2 $ \pair -> do
          made <- socketPair 1 1 0 pair
          unless (made == 0) (fail "no pair of sockets")
          (,) . Fd <$> peekElemOff pair 0 <*> (Fd <$> peekElemOff pair 1)
        -- It answers the question for a terminal with an error of its own.
        alone <- Fd <$> socketAlone 2 1 0
        -- Only the copies made below can be inherited, so that each result belongs to one of them.
        forM_ [file,plain,folder,reader,writer,one,two,alone] $ \fd -> setFdOption fd CloseOnExec True
        let others = [("a device",file),("a plain file",plain),("a directory",folder),("a pipe",reader),("a socket",one),("an unconnected socket",alone)]
        both ("limit " ++ name) clear
        forM_ spots $ \n -> do
          let label what = "limit " ++ name ++ " with " ++ what ++ " at " ++ show n
          with stdInput False n $ set value >> both (label "a terminal") (if n < cutoff then clear else Nothing) `finally` set (softLimit before)
          with stdInput True n $ set value >> both (label "a marked terminal") clear `finally` set (softLimit before)
          -- What is no terminal is nobody's concern here. It stays open and as it was.
          forM_ (if n < 160 then [] else others) $ \(what,other) -> with other False n $ do
            set value >> both (label what) clear `finally` set (softLimit before)
            marked <- queryFdOption (Fd n) CloseOnExec
            when marked (putStrLn ("wrong " ++ label what ++ ": changed"))
        mapM_ closeFd [file,plain,folder,reader,writer,one,two,alone]
        putStrLn ("limit " ++ name ++ ": checked")
      try' name value = do
        accepted <- tryIO (set value)
        now <- softLimit <$> getResourceLimit ResourceOpenFiles
        set (softLimit before)
        if isLeft accepted || now /= value then putStrLn ("limit " ++ name ++ ": not accepted by this system") else check name value 0
  -- The runtime has numbers of its own.
  forM_ spots $ \n -> tryIO (queryFdOption (Fd n) CloseOnExec) >>= \used -> unless (isLeft used) (fail "test descriptor already in use")
  -- The detector sees each of them when nothing is kept away.
  forM_ spots $ \n -> with stdInput False n (seen TerminalInput >>= (@?= Just [C.pack (show n), "done"]))
  check "160" (ResourceLimit 160) 160
  check "1024" (ResourceLimit 1024) 1024
  try' "unlimited" ResourceLimitInfinity
  forM_ [2^(31::Int), 2^(32::Int) - 1, 2^(32::Int) + 5, 2^(32::Int) + 65, 2^(63::Int) - 2] $ \n -> try' (show n) (ResourceLimit n)
  putStrLn "limits checked"
captureHost "pipes" = do
  -- Here the closing of low numbers cannot help: the pipe lies above a limit that is lowered while the pipe exists. That
  -- is done in this process only. One launch is held there, and another one starts, if it can.
  before <- getResourceLimit ResourceOpenFiles
  let cutoff = 200 :: CInt
      free = [100 .. cutoff - 1]
      lookFor = proc "/bin/sh" ["-c", "n=" ++ show cutoff ++ "; while [ $n -lt 260 ]; do [ ! -p /dev/fd/$n ] || echo foreign; n=$((n+1)); done; echo done"]
      tell name result = do
        output <- expectExit ExitSuccess result
        putStrLn ("child of the " ++ name ++ ": " ++ unwords (nub (map C.unpack (C.words (C.concat (streamPieces (capturedOut output)))))))
      lower = setResourceLimit ResourceOpenFiles before { softLimit = ResourceLimit (fromIntegral cutoff) }
      restore = setResourceLimit ResourceOpenFiles before
  -- The detector sees an ordinary pipe up there.
  (reader, writer) <- createPipe
  bracket (dupTo reader (Fd 210)) closeFd $ \high -> do
    setFdOption high CloseOnExec False
    (lower >> capture IsolatedInput Diagnostics lookFor >>= tell "detector") `finally` restore
  mapM_ closeFd [reader, writer]
  -- Everything below is taken, so that the next pipe is a high one.
  source <- openFd "/dev/null" ReadWrite defaultFileFlags
  taken <- filterM (\n -> isLeft <$> tryIO (queryFdOption (Fd n) CloseOnExec)) [3 .. cutoff - 1]
  forM_ taken $ \n -> dupTo source (Fd n) >> setFdOption (Fd n) CloseOnExec True
  between <- newEmptyMVar
  other <- newEmptyMVar
  first' <- newIORef True
  let hold = do
        mine <- readIORef first'
        when mine $ do
          writeIORef first' False
          mapM_ (closeFd . Fd) (filter (`elem` free) taken)
          lower
          putMVar between ()
          -- It gets a second. If it has to wait for this launch it uses all of it.
          void (timeout 1000000 (readMVar other))
  flip finally restore $
    withAsync (captureStaged unstaged { unmarked = hold } [] (Feed "") Diagnostics lookFor) $ \slow -> do
      takeMVar between
      capture (Feed "") Diagnostics lookFor >>= tell "other launch"
      putMVar other ()
      wait slow >>= tell "held launch"
      capture IsolatedInput Diagnostics lookFor >>= tell "next launch"
  putStrLn "pipes checked"
captureHost "closed-input" = do
  closeFd stdInput
  let payload = "private\0bytes\n"
  resultOfCommand <- capture (Feed payload) MachineStdout (proc "/bin/sh" ["-c", "cat"])
  output <- expectExit ExitSuccess resultOfCommand
  completeStdout output @?= Just payload
  inputStatus output @?= Fed
  putStrLn "private feed delivered"
captureHost "auto-reap" = do
  _ <- installHandler sigCHLD Ignore Nothing
  response <- capture (Feed "") Diagnostics (proc "/bin/sh" ["-c", ": > unowned"])
  case response of
    LaunchFailed _ -> putStrLn "launch refused"
    _ -> fail "launched when the child could not be waited for"
captureHost "writer" = do
  forM_ [sigTERM, sigHUP] $ \s -> void (installHandler s Ignore Nothing)
  leader <- getParentProcessID
  let watch = do
        parent <- getParentProcessID
        released <- doesFileExist "release"
        if released then writeFile "late-write" "" else do
          when (parent /= leader) $ do
            recorded <- doesFileExist "writer-outlived-leader"
            unless recorded (writeFile "writer-outlived-leader" "")
          threadDelay 10000
          watch
  writeFile "writer-ready" ""
  timeout 12000000 watch >>= maybe (fail "writer release expired") return
captureHost invalid = fail ("unknown capture fixture " ++ invalid)

isolationWorker :: String -> Fd -> FilePath -> IO ()
isolationWorker "inherited" descriptor expected = do
  actual <- getTerminalName descriptor
  unless (actual == expected) (fail "the positive control did not inherit the same terminal")
  putStrLn "extra terminal inherited"
  C.hPutStrLn stderr "positive stderr"
  hFlush stdout
  hFlush stderr
isolationWorker "isolated" descriptor _ = do
  eof <- B.null <$> B.hGetSome stdin 1
  terminal <- tryIO (openFd "/dev/tty" ReadWrite defaultFileFlags)
  mapM_ closeFd terminal
  fd <- tryIO (getTerminalAttributes descriptor)
  ttyInput <- tryIO (getTerminalAttributes stdInput)
  unless (eof && isLeft terminal && isLeft fd && isLeft ttyInput) (fail "isolation failed")
  putStrLn "EOF, no tty, no extra fd"
  C.hPutStrLn stderr "separate"
  hFlush stdout
  hFlush stderr
isolationWorker invalid _ _ = fail ("unknown isolation fixture " ++ invalid)

waitForFile :: Sandbox -> FilePath -> Assertion
waitForFile sandbox name = void $ within name $
  eventually name $ do
    ready <- doesFileExist (sandboxRoot sandbox </> name)
    return (if ready then Just () else Nothing)

readPids :: Sandbox -> IO [ProcessID]
readPids sandbox = do
  ids <- map read . words <$> readFile (sandboxRoot sandbox </> "child-pids")
  length ids @?= 2
  return ids

waitGone :: [ProcessID] -> IO ()
waitGone ids = within "isolated worker and its group member are gone" $
  eventually "the isolated processes to exit" $ do
    alive <- or <$> mapM exists ids
    return (if alive then Nothing else Just ())

exists :: ProcessID -> IO Bool
exists pid = either (const False) (const True) <$> tryIO (signalProcess nullSignal pid)

tryIO :: IO a -> IO (Either IOException a)
tryIO = try
