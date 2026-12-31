{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The direct child determines the exit status. Its pipes may belong to other processes by then.
module Capture
  ( Input(..), InputStatus(..), StdoutMode(..), CommandResult(..), Captured(..), Stream(..), StreamEnd(..)
  , LineSample(..), splitSample, MachineFormat(..), streamImportant, streamDisplayPieces, streamExtraSamples, streamKnownLines
  , capture, captureManual, captureMasked, captureStaged, Stages(..), unstaged, machineFailureDiagnostics, retainedBytes, drainGrace, LostChild(..)
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, poll, wait, withAsync)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (Exception(..), asyncExceptionFromException, asyncExceptionToException,
                          bracketOnError, finally, mask, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import DiagnosticEvidence (SamplePriority(DiagnosticSample), conventionalCue, diagnosticCue, evidenceText, explicitDiagnostic,
                           samplePriority, standaloneConventional, toolDiagnosticContext)
import Foreign.C.Error (Errno(..), eNOEXEC)
import Foreign.C.Types (CInt(..))
import GHC.Clock (getMonotonicTime)
import GHC.IO.Exception (IOException(ioe_description, ioe_errno))
import GHC.IO.Handle.FD (fdToHandle')
import System.Exit (ExitCode(..))
import Publish.Diagnostic (Redactor, redact, redactor)
import System.IO (BufferMode(NoBuffering), Handle, IOMode(ReadMode, WriteMode), hClose, hSetBuffering, openBinaryFile)
import System.IO.Error (ioeGetErrorType, ioeGetLocation, isDoesNotExistError, isPermissionError)
import qualified System.Posix.IO as Posix
import System.Posix.Signals (Signal, sigKILL, sigTERM, signalProcess, signalProcessGroup)
import System.Posix.Types (ProcessID)
import System.Process
  ( CreateProcess(..), ProcessHandle, StdStream(..), createProcess_, getPid, waitForProcess
  )
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

data Input = TerminalInput | IsolatedInput | Feed ByteString
  deriving (Eq, Show)

data InputStatus = NoFeed | Fed | FeedIncomplete | FeedFailed String
  deriving (Eq, Show)

data StdoutMode = Diagnostics | MachineStdout
  deriving (Eq, Show)

data CommandResult
  = LaunchFailed String       -- ^ we did not ask for the program, or something else than the program was in the way
  | NoProgram String          -- ^ the system was asked for Git and could not start it; nothing of it ran
  | Exited ExitCode Captured
  deriving (Eq, Show)

data Captured = Captured
  { capturedOut :: Stream
  , capturedErr :: Stream
  , completeStdout :: Maybe ByteString
  , inputStatus :: InputStatus
  } deriving (Eq, Show)

data Stream = Stream
  { streamPieces :: [ByteString]       -- ^ Separate pieces have a gap between them.
  , streamSamples :: [LineSample]
  , streamTruncated :: Bool
  , streamEnd :: StreamEnd
  , streamTail :: (Int, Bool)          -- ^ Projected offset and whether it starts at a line boundary.
  , streamHadBytes :: Bool             -- ^ Any bytes read before masking and retention.
  } deriving (Eq, Show)

data LineSample = LineSample
  { sampleOffset :: !Int
  , sampleText :: !ByteString
  , sampleHasGap :: !Bool
  , sampleConventionalCue :: !Bool
  , sampleTerminated :: !Bool
  , sampleEvidence :: !(Maybe SamplePriority)
  } deriving (Eq, Show)

data MachineFormat = PathReadback | CountReadback | PorcelainLines | RefLines | ObjectLines
                   | ConfigRecords | AbsolutePathReply | OpaqueFacts
  deriving (Eq)

streamImportant :: Stream -> [ByteString]
streamImportant = map sampleText . streamSamples

data StreamEnd = Complete | PipeStillOpen | ReadFailed String
  deriving (Eq, Show)

-- | Prepare an unusable machine reply for display. Only genuinely retained
-- diagnostic lines may contribute stdout; the original machine data, capture
-- state and the independent stderr evidence are separate concerns.
machineFailureDiagnostics :: MachineFormat -> CommandResult -> CommandResult
machineFailureDiagnostics format result = case result of
  Exited code output ->
    let stdoutProjection = capturedOut output
        stderrProjection = capturedErr output
        raw = completeStdout output
        candidates
          | readableReply format code raw stdoutProjection =
              stdoutDiagnostics format stdoutProjection
          | otherwise = []
        emitted = maybe (any (not . B.null) (streamPieces stdoutProjection)) (not . B.null) raw
        noStderr = all (C.all isSpace) (streamPieces stderrProjection ++ streamImportant stderrProjection)
        shown
          | null candidates = ["Unclassified stdout was withheld" | emitted && noStderr]
          | otherwise = candidates
    in Exited code output { capturedOut = stdoutProjection { streamPieces = [C.intercalate "\n" shown | not (null shown)]
                                                           , streamSamples = [] }
                          , completeStdout = Nothing }
  _ -> result

readableReply :: MachineFormat -> ExitCode -> Maybe ByteString -> Stream -> Bool
readableReply OpaqueFacts _ _ _ = False
readableReply PathReadback ExitSuccess _ _ = False
readableReply CountReadback ExitSuccess _ _ = False
readableReply format _ (Just bytes) _ = not (containsRecords bytes)
  where containsRecords text = case format of
          PathReadback -> B.elem 0 text || rawDiff text || any stagedHeader (C.lines text)
          CountReadback -> B.elem 0 text || rawDiff text
          ConfigRecords -> B.elem 0 text || any configKey (C.lines text)
          AbsolutePathReply -> B.elem 0 text || any absolutePath (C.lines text)
          _ -> B.elem 0 text
        rawDiff text = ":" `B.isPrefixOf` text || "\n:" `B.isInfixOf` text
        stagedHeader line =
          let (mode, rest) = B.splitAt 6 line
          in B.length mode == 6 && " " `B.isPrefixOf` rest && C.all (\char -> char >= '0' && char <= '7') mode
        configKey line = any (`B.isPrefixOf` C.map toLower line)
          ["push.recursesubmodules", "submodule."]
        absolutePath line = "/" `B.isPrefixOf` line || "\"/" `B.isPrefixOf` line
readableReply format _ Nothing projection
  | format `elem` [ObjectLines, PorcelainLines, RefLines] = not (any (B.elem 0) (streamPieces projection))
readableReply _ _ Nothing _ = False

-- Prefer a complete edge line over the bounded sample taken from that same
-- projected occurrence. A sampled gap is metadata, not a string heuristic.
stdoutDiagnostics :: MachineFormat -> Stream -> [ByteString]
stdoutDiagnostics format output =
  [ sampleText line | line <- streamKnownLines output, eligible line ]
  where
    eligible line
      | needsTerminator && not (sampleTerminated line) = False
      | format == PorcelainLines && porcelainRecord leading = False
      | format == RefLines && not (hasAsciiSpace leading || hasAsciiSpace ending) = False
      | sampleHasGap line =
          (toolDiagnosticContext text && sampleConventionalCue line) || explicitDiagnostic text (C.unpack ending)
      | otherwise =
          explicitDiagnostic text "" || standaloneConventional text
            || (toolDiagnosticContext text && conventionalCue (evidenceText text))
      where
        leading = if sampleHasGap line then B.take lineHeadBytes (sampleText line) else sampleText line
        ending = if sampleHasGap line then B.drop (lineHeadBytes + B.length lineGap) (sampleText line) else B.empty
        text = C.unpack leading
    needsTerminator = streamEnd output /= Complete || format == PathReadback
    -- Git refs cannot contain ASCII whitespace, but may contain high bytes.
    hasAsciiSpace = B.any (\byte -> byte == 32 || (byte >= 9 && byte <= 13))
    porcelainRecord line = any (`B.isPrefixOf` line) ["# ", "1 ", "2 ", "u ", "? ", "! "]
streamDisplayPieces :: Stream -> [ByteString]
streamDisplayPieces output = case streamPieces output of
  [headPiece, tailPiece] | fst (streamTail output) == B.length headPiece -> [headPiece <> tailPiece]
  pieces -> pieces

streamKnownLines :: Stream -> [LineSample]
streamKnownLines output = Map.elems (edgeLines output `Map.union` linesByOffset (streamSamples output))

streamExtraSamples :: Stream -> [LineSample]
streamExtraSamples output = Map.elems (linesByOffset (streamSamples output) `Map.difference` edgeLines output)

linesByOffset :: [LineSample] -> Map.Map Int LineSample
linesByOffset = Map.fromList . map (\line -> (sampleOffset line, line))

edgeLines :: Stream -> Map.Map Int LineSample
edgeLines output = linesByOffset $ case streamDisplayPieces output of
  [complete] -> completeLines final 0 complete
  [headPiece, tailPiece] -> completeLines False 0 headPiece ++ tailLines tailPiece
  _ -> []
  where
    final = streamEnd output == Complete
    tailLines tailPiece
      | atBoundary = completeLines final offset tailPiece
      | otherwise = case C.break (== '\n') tailPiece of
          (fragment, rest) -> completeLines final (offset + B.length fragment + 1) (B.drop 1 rest)
      where (offset, atBoundary) = streamTail output

completeLines :: Bool -> Int -> ByteString -> [LineSample]
completeLines final offset bytes = case C.break (== '\n') bytes of
  (line, rest)
    | B.null rest -> [LineSample offset line False False False Nothing | final && not (B.null line)]
    | otherwise -> LineSample offset line False False True Nothing : completeLines final (offset + B.length line + 1) (B.drop 1 rest)

-- | Time for both pipes together once the direct exit has been observed, in microseconds.
drainGrace :: Int
drainGrace = 125000

-- | Give interrupted Git a chance to release its locks before escalation.
-- This does not apply to a command that is still running normally.
cancellationGrace :: Int
cancellationGrace = 2000000

-- | How long a process that a failed Git has left behind can take to end,
-- in seconds.
settlingTime :: Double
settlingTime = 2

prefixBytes, suffixBytes, lineBytes, importantLines :: Int
prefixBytes = 4096
suffixBytes = 8192
lineBytes = 512
importantLines = 6

retainedBytes :: Int
retainedBytes = prefixBytes + suffixBytes + lineBytes * importantLines

-- | Every Git command uses a private Feed, even for empty input. Manual
-- gets /dev/null. Only an explicit test of terminal inheritance uses Inherit.
capture :: Input -> StdoutMode -> CreateProcess -> IO CommandResult
capture = captureWith unstaged Nothing

-- Keep the isolated shell's streams unmasked. The permission check,
-- like Git's, belongs inside the final launch lock.
captureManual :: IO (Either String ()) -> CreateProcess -> IO CommandResult
captureManual check = captureWith unstaged { permission = check } Nothing IsolatedInput Diagnostics

captureMasked :: [ByteString] -> Input -> StdoutMode -> CreateProcess -> IO CommandResult
captureMasked = captureStaged unstaged

-- | What has to happen at a certain point of a launch.
data Stages = Stages
  { permission :: IO (Either String ())  -- ^ asked last, when this launch cannot have to wait any more. It starts no process
  , unmarked   :: IO ()                  -- ^ while a pipe of ours can still be inherited, for tests only
  }

unstaged :: Stages
unstaged = Stages (return (Right ())) (return ())

captureStaged :: Stages -> [ByteString] -> Input -> StdoutMode -> CreateProcess -> IO CommandResult
captureStaged stages addresses =
  -- The strict overlap in Redactor settles its secret list before either reader starts.
  let !projection = redactor addresses
  in captureWith stages (Just projection)

-- | Held from the last look before a launch until the child has been started.
--
-- A new pipe can be inherited until it has been marked. A child that another thread starts in between would keep the end
-- of a pipe that is not its own, and somebody would wait for that end. The library has a lock of this kind for the start
-- alone. A launch that waits here can be cancelled, and what was permitted before the wait is asked again after it.
launching :: MVar ()
launching = unsafePerformIO (newMVar ())
{-# NOINLINE launching #-}

captureWith :: Stages -> Maybe Redactor -> Input -> StdoutMode -> CreateProcess -> IO CommandResult
captureWith stages projection input mode spec = mask $ \restore -> do
    started <- withMVar launching (const (start (permission stages)))
    case started of
      Left problem -> return problem
      Right (child, source, out, err, copies) -> do
        finished <- newIORef False
        let owned = Child input child finished
            release = do
              mapM_ close copies
              mapM_ (close . fst) source
              close out
              close err
        (mapM_ hClose copies >> restore (collect projection mode explain owned out err source))
          `finally` uninterruptibleMask_ (retire owned `finally` release)
  where
    start permitted = do
      allowed <- canWait
      safe <- if isolated then canIsolate else return 1
      if allowed == 0 then return (Left (LaunchFailed "Cannot keep ownership of child processes"))
      else if safe == 0 then return (Left (LaunchFailed unsafeTerminal))
      else permitted >>= either (return . Left . LaunchFailed) (const (either (Left . notStarted) Right <$> tryIO launch))
    -- The process library names the step that failed at the end of the location. A working directory that is gone is
    -- another step. Where it searches PATH itself, its error number says nothing. Only Git is fed; what the user
    -- starts otherwise keeps the system's own words.
    notStarted problem
      | Feed _ <- input = fed problem
      | otherwise = LaunchFailed (explain problem)
    fed problem
      | step == "find_executable" || step `elem` starting && (isDoesNotExistError problem || isPermissionError problem) =
          NoProgram "not found or not executable on PATH"
      | step `elem` starting && (Errno <$> ioe_errno problem) == Just eNOEXEC = NoProgram "not a program that this system can run"
      -- Too large an environment or too little memory, for example. That says nothing about the program.
      -- The system's own words for its error number have no path in them.
      | step `elem` starting = NoProgram ("the system reports: " ++ ioe_description problem)
      | otherwise = LaunchFailed (explain problem)
      where step = reverse (takeWhile (/= ' ') (reverse (ioeGetLocation problem)))
            starting = ["execve", "execvpe", "execvp"]
    unsafeTerminal = "Cannot isolate inherited terminal descriptors. Close other copies of the terminal in the shell that "
      ++ "starts RepoConductor, or give that shell a finite soft limit for open files that is above them"
    explain = case input of Feed _ -> show . ioeGetErrorType; _ -> show
    isolated = input /= TerminalInput
    prepare = case input of
      TerminalInput -> return (Inherit, Nothing, [])
      IsolatedInput -> do
        file <- openBinaryFile "/dev/null" ReadMode
        return (UseHandle file, Nothing, [file])
      Feed bytes -> do
        (reader, writer) <- privatePipe (unmarked stages)
        return (UseHandle reader, Just (writer, bytes), [reader])
    closeInput (_, source, copies) = mapM_ (close . fst) source >> mapM_ close copies
    closePair (reader, writer) = close reader >> close writer
    -- CreatePipe would convert raw descriptors to Handles *after* launch.
    -- Supply all handles up front. createProcess_ leaves their closure to
    -- this owner, once the child is covered by the finalizer above.
    launch = bracketOnError prepare closeInput $ \(stdinSpec, source, copies) ->
      bracketOnError (privatePipe (unmarked stages)) closePair $ \(out, stdoutCopy) ->
        bracketOnError (privatePipe (unmarked stages)) closePair $ \(err, stderrCopy) -> do
          (_, _, _, child) <- createProcess_ "capture" spec
            { std_in = stdinSpec, std_out = UseHandle stdoutCopy, std_err = UseHandle stderrCopy
            , new_session = isolated, close_fds = isolated, delegate_ctlc = False
            }
          return (child, source, out, err, stdoutCopy : stderrCopy : copies)

-- A caller can have closed fd 0. Keep remapping sources above all three
-- standard descriptors, including when a second launch is in progress.
-- UseHandle restores blocking mode for the child's ends. The collector
-- needs nonblocking handles so even a full pipe can be cancelled.
privatePipe :: IO () -> IO (Handle, Handle)
privatePipe between = do
  (reader, writer) <- Posix.createPipe
  let release = void . tryIO . Posix.closeFd
      convert fd mode = do
        Posix.setFdOption fd Posix.CloseOnExec True
        fdToHandle' (fromIntegral fd) Nothing True "capture pipe" mode True
  between `onException` (release reader >> release writer)
  if reader < 3 || writer < 3
    then privatePipe between `finally` (release reader >> release writer)
    else do
      first <- convert reader ReadMode `onException` (release reader >> release writer)
      second <- convert writer WriteMode `onException` (close first >> release writer)
      return (first, second)

-- | Start both drains before feeding. Each scope installs retirement before
-- it can be interrupted, including if starting the next worker fails. Keep
-- the working readers and writer running until the process has been stopped:
-- premature EOF can change a mutation and SIGPIPE can defeat lock cleanup.
collect
  :: Maybe Redactor -> StdoutMode -> (IOException -> String) -> Child -> Handle -> Handle -> Maybe (Handle, ByteString)
  -> IO CommandResult
collect projection mode explain child out err input = mask $ \restore -> do
  stdout <- newIORef emptyBuffer
  stderr <- newIORef emptyBuffer
  settlement <- newIORef (maybe NoFeed (const FeedIncomplete) input)
  let worker action use = withAsync (restore action) $ \task -> use task `onException` retire child
      gather tasks = restore $ do
        -- No out-of-scope link can interrupt the next repository. A failed
        -- worker must also break the wait for a child blocked on its pipe.
        let check task = poll task >>= mapM_ (either throwIO return)
        (code, left) <- directExit (mode == Diagnostics) child (mapM_ check tasks)
        ended <- timeout drainGrace (mapM_ wait tasks)
        when (ended == Nothing) (mapM_ cancel tasks)
        outBuffer <- readIORef stdout
        errBuffer <- readIORef stderr
        applied <- readIORef settlement
        let whole
              | mode == MachineStdout && end outBuffer == Complete = Just (B.concat (reverse (chunks outBuffer)))
              | otherwise = Nothing
        let result = Exited code (Captured (stream outBuffer) (stream errBuffer) whole applied)
        when left (throwIO (LostChild "cannot tell whether a process that Git started is still writing" (Just result)))
        return result
  worker (drain explain projection (mode == MachineStdout) out stdout) $ \outReader ->
    worker (drain explain projection False err stderr) $ \errReader -> case input of
      Nothing -> gather [outReader, errReader]
      Just (pipe, bytes) -> worker (feed explain pipe bytes settlement) $ \writer ->
        gather [outReader, errReader, writer]

-- | With no buffered bytes to flush, cancellation can close a pipe even when
-- another process keeps the read end and never drains it.
feed :: (IOException -> String) -> Handle -> ByteString -> IORef InputStatus -> IO ()
feed explain handle bytes settlement = do
  written <- tryIO (hSetBuffering handle NoBuffering >> B.hPut handle bytes >> hClose handle)
  writeIORef settlement (either (FeedFailed . explain) (const Fed) written)
  either (const (close handle)) (const (return ())) written

foreign import ccall safe "repoconductor_can_isolate" canIsolate :: IO CInt
foreign import ccall unsafe "repoconductor_can_wait" canWait :: IO CInt
foreign import ccall safe "repoconductor_group_stopped" groupStopped :: CInt -> CInt -> IO CInt
foreign import ccall unsafe "repoconductor_child_exit" childExit :: CInt -> IO CInt

foreign import ccall safe "repoconductor_group_others" groupOthers :: CInt -> IO CInt

-- | After launch a lost wait right is a batch failure: it would be unsafe to
-- hand a sibling the same repository without knowing the writer has stopped.
-- The result is there if the command itself has ended.
data LostChild = LostChild String (Maybe CommandResult) deriving Show

instance Exception LostChild where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException
  displayException (LostChild why _) = "RepoConductor " ++ why

lost :: String -> LostChild
lost detail = LostChild ("cannot establish that an owned process has stopped (" ++ detail ++ ")") Nothing

ownedExit :: ProcessID -> IO CInt
ownedExit pid = do
  status <- childExit (fromIntegral pid)
  when (status < 0) (throwIO (lost ("waitid " ++ show status)))
  return status

-- One owner, one retirement. The flag also covers an exception during
-- escalation itself: no outer fallback can try to signal a second time.
data Child = Child Input ProcessHandle (IORef Bool)

retire :: Child -> IO ()
retire child@(Child _ _ finished) = uninterruptibleMask_ $ do
  done <- readIORef finished
  unless done (void (finish child True))

finish :: Child -> Bool -> IO ExitCode
finish (Child input handle finished) stop = do
  writeIORef finished True
  when stop $ do
    pid <- getPid handle >>= maybe (throwIO (lost "no child during retirement")) return
    case input of
      Feed _ -> stopGroup handle pid
      IsolatedInput -> signalGroup handle sigKILL pid
      TerminalInput -> do
        _ <- ownedExit pid
        void (tryIO (signalProcess sigTERM pid))
        threadDelay cancellationGrace
        status <- ownedExit pid
        when (status == 0) (signalProcess sigKILL pid)
  reap handle

reap :: ProcessHandle -> IO ExitCode
reap handle = do
  result <- tryIO (waitForProcess handle)
  case result of
    Left err -> throwIO (lost ("wait failed, errno " ++ show (ioe_errno err)))
    Right code -> return code

-- Only this thread can wait. Poll without reaping: on a signal to Git
-- alone its descendants can still be writing. For an ordinary exit the
-- definitive wait ends all authority before the independent pipe drain.
--
-- Git collects the processes that work for it before it succeeds. When it
-- fails it can leave one behind, such as the receiver of a push whose reply
-- was damaged, and that one can still write. A helper that was meant to stay
-- looks the same from here. So a failed action keeps its reservation for a
-- while, unwaited for and without any signal, until nobody else is left. The
-- second result says that somebody may be. An interruption during that time
-- retires the whole group, as it does before the exit.
directExit :: Bool -> Child -> IO () -> IO (ExitCode, Bool)
directExit acting child@(Child input handle finished) check = do
  let disown = writeIORef finished True
  pid <- getPid handle >>= maybe (disown >> throwIO (lost "no child during observation")) return
  let git = case input of Feed _ -> True; _ -> False
      collected left stop = (\code -> Right (code, left)) <$> finish child stop
      observe deadline = do
        status <- ownedExit pid `onException` disown
        now <- getMonotonicTime
        others <- if status == 3 && git && acting then groupOthers (fromIntegral pid) else return 0
        case status of
          0 -> return (Left Nothing)
          2 -> collected False git
          _ | others == 0 -> collected False False
            | maybe False (now >=) deadline -> collected True False
            | otherwise -> return (Left (Just (maybe (now + settlingTime) id deadline)))
      -- The time runs from the first look that found the child ended.
      loop deadline = uninterruptibleMask_ (observe deadline) >>=
        either (\next -> check >> threadDelay 5000 >> loop next) return
  loop Nothing

-- The new session's group belongs to the unreaped child. Keep that
-- reservation through escalation even if TERM makes the leader exit first.
-- A vanished group is already stopped. Never signal after a consuming wait.
signalGroup :: ProcessHandle -> Signal -> ProcessID -> IO ()
signalGroup handle signal pid = do
  _ <- ownedExit pid
  sent <- tryIO (signalProcessGroup signal pid)
  case sent of
    Left err | not (isDoesNotExistError err) -> do
      -- A failure to control the rest of the group does not remove
      -- our obligation to reap a leader we still know has exited.
      stopped <- maybe (return 0) (groupStopped (fromIntegral pid)) (ioe_errno err)
      unless (stopped == 1) $ do
        status <- ownedExit pid
        when (status > 0) (void (reap handle))
        throwIO (lost ("group signal " ++ show signal ++ ", errno " ++ show (ioe_errno err)))
    _ -> return ()

stopGroup :: ProcessHandle -> ProcessID -> IO ()
stopGroup handle pid = do
  signalGroup handle sigTERM pid
  threadDelay cancellationGrace
  signalGroup handle sigKILL pid

close :: Handle -> IO ()
close = void . tryIO . hClose

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

data Buffer = Buffer
  { front :: !ByteString
  , back :: !ByteString
  , clipped :: !Bool
  , partialLine :: !PendingLine
  , interesting :: ![(SamplePriority, LineSample)]
  , projectedBytes :: !Int
  , tailAtBoundary :: !Bool
  , chunks :: ![ByteString]
  , end :: !StreamEnd
  , hadBytes :: !Bool
  }

emptyBuffer :: Buffer
emptyBuffer = Buffer B.empty B.empty False (emptyLine 0) [] 0 True [] PipeStillOpen False

data PendingLine = PendingLine !Int !ByteString !ByteString !Bool

emptyLine :: Int -> PendingLine
emptyLine offset = PendingLine offset B.empty B.empty False

lineHeadBytes :: Int
lineHeadBytes = lineBytes `div` 2

lineGap :: ByteString
lineGap = " [line middle omitted] "

-- For a sample with sampleHasGap, even a clipped prefix can contain
-- part of the inserted marker. Only these two fragments came from the pipe.
splitSample :: ByteString -> (ByteString, ByteString)
splitSample bytes = (leading, B.drop (B.length lineGap) rest)
  where (leading, rest) = B.splitAt lineHeadBytes bytes

drain :: (IOException -> String) -> Maybe Redactor -> Bool -> Handle -> IORef Buffer -> IO ()
drain explain projection keepAll handle buffer = do
  result <- tryIO (loop projection)
  modifyIORef' buffer (\s -> s { end = either (ReadFailed . explain) (const Complete) result })
  -- A failed stream has no remaining consumer. Do not leave a writer
  -- waiting for a full pipe while the collector waits for that writer.
  either (const (close handle)) (const (return ())) result
  where
    loop projectionState = do
      bytes <- B.hGetSome handle 8192
      let done = B.null bytes
          (display, nextState, omitted) = case projectionState of
            Nothing -> (bytes, Nothing, False)
            Just state -> let (text, next, hidden) = redact done bytes state in (text, Just next, hidden)
      current <- readIORef buffer
      let updated = append display current
          !next = updated
            { clipped = clipped updated || omitted
            , chunks = if keepAll && not done then bytes : chunks current else chunks current
            , hadBytes = hadBytes current || not done
            }
      writeIORef buffer next
      unless done (loop nextState)

append :: ByteString -> Buffer -> Buffer
append bytes buffer = buffer
  { front = beginning
  , back = B.copy ending
  , clipped = clipped buffer || B.length lastBytes > suffixBytes
  , partialLine = pending
  , interesting = found
  , projectedBytes = nextOffset
  , tailAtBoundary = atBoundary
  }
  where
    (first, rest) = B.splitAt (prefixBytes - B.length (front buffer)) bytes
    beginning = front buffer <> first
    lastBytes = back buffer <> rest
    ending = B.takeEnd suffixBytes lastBytes
    dropped = B.length lastBytes - B.length ending
    atBoundary
      | dropped > 0 = B.index lastBytes (dropped - 1) == 10
      | not (B.null (back buffer)) = tailAtBoundary buffer
      | otherwise = B.null beginning || B.last beginning == 10
    at = projectedBytes buffer
    nextOffset = at + B.length bytes
    (pending, found) = collectLines at (partialLine buffer) (interesting buffer) bytes

collectLines :: Int -> PendingLine -> [(SamplePriority, LineSample)] -> ByteString -> (PendingLine, [(SamplePriority, LineSample)])
collectLines at partial seen bytes =
  let (part, remaining) = C.break (== '\n') bytes
      line = extendLine part partial
      nextOffset = at + B.length part + 1
  in case B.uncons remaining of
       Nothing -> (line, seen)
       Just (_, next) -> collectLines nextOffset (emptyLine nextOffset) (remember True True line seen) next

extendLine :: ByteString -> PendingLine -> PendingLine
extendLine fragment (PendingLine offset beginning ending omitted) =
  PendingLine offset (B.copy (beginning <> first)) (B.copy (B.takeEnd capacity lastBytes))
    (omitted || B.length lastBytes > capacity)
  where
    capacity = lineBytes - lineHeadBytes
    (first, rest) = B.splitAt (lineHeadBytes - B.length beginning) fragment
    lastBytes = ending <> rest

lineEvidence :: Bool -> PendingLine -> (ByteString, Maybe SamplePriority, Bool)
lineEvidence complete (PendingLine _ beginning ending omitted)
  | not omitted = (whole, samplePriority (C.unpack (trimEnd whole)), False)
  | otherwise = (beginning <> lineGap <> lastBytes, max leadingCue endingCue, conventional)
  where
    whole = beginning <> ending
    offset = B.length ending - (lineBytes - lineHeadBytes - B.length lineGap)
    lastBytes = B.drop offset ending
    wordByte char = isAlphaNum char || char == '_'
    trimEnd = if complete then id else C.dropWhileEnd wordByte
    safeBeginning = C.unpack (C.dropWhileEnd wordByte beginning)
    leadingCue = samplePriority safeBeginning
    safeEnd
      | wordByte (C.index ending (offset - 1)) = C.dropWhile wordByte lastBytes
      | otherwise = lastBytes
    endingCue
      | diagnosticCue (Nothing, C.unpack (trimEnd safeEnd)) = Just DiagnosticSample
      | otherwise = Nothing
    conventional = conventionalCue (evidenceText safeBeginning)
      || conventionalCue (evidenceText (C.unpack (trimEnd safeEnd)))

-- Protect stronger evidence from later progress. Samples stay newest first
-- so eviction can prefer the oldest peer without changing saved order.
remember :: Bool -> Bool -> PendingLine -> [(SamplePriority, LineSample)] -> [(SamplePriority, LineSample)]
remember complete terminated pending@(PendingLine offset _ _ omitted) seen = case rank of
  Just priority
    | any ((== line) . sampleText . snd) seen -> seen
    | length seen < importantLines -> keep priority seen
    | priority >= weakest -> keep priority (reverse (evict (reverse seen)))
  _ -> seen
  where
    (line, rank, conventional) = lineEvidence complete pending
    weakest = minimum (map fst seen)
    keep priority samples =
      let !sample = LineSample offset (B.copy line) omitted conventional terminated (Just priority)
      in (priority, sample) : samples
    evict [] = []
    evict (sample : older)
      | fst sample == weakest = older
      | otherwise = sample : evict older

stream :: Buffer -> Stream
stream buffer = Stream
  { streamPieces = filter (not . B.null) $
      if clipped buffer then [front buffer, back buffer] else [front buffer <> back buffer]
  , streamSamples = map snd (reverse (remember (end buffer == Complete) False (partialLine buffer) (interesting buffer)))
  , streamTruncated = clipped buffer
  , streamEnd = end buffer
  , streamTail = (projectedBytes buffer - B.length (back buffer), tailAtBoundary buffer)
  , streamHadBytes = hadBytes buffer
  }
