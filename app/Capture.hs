{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The direct child determines the exit status. Its pipes may belong to other processes by then.
module Capture
  ( Input(..), InputStatus(..), StdoutMode(..), CommandResult(..), Captured(..), Stream(..), StreamEnd(..)
  , capture, captureMasked, withoutMachineStdout, failedReadbackDiagnostics, retainedBytes, drainGrace
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, link, wait, waitBoth, withAsync)
import Control.Exception (IOException, finally, mask, try)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isAlphaNum, isSpace)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import DiagnosticEvidence (SamplePriority(DiagnosticSample), diagnosticCue, explicitDiagnostic, samplePriority)
import System.Exit (ExitCode(..))
import Publish.Diagnostic (Redactor, redact, redactor)
import System.IO (BufferMode(NoBuffering), Handle, IOMode(ReadMode), hClose, hSetBuffering, openBinaryFile)
import System.Posix.Signals (sigKILL, signalProcess, signalProcessGroup)
import System.Process
  ( CreateProcess(..), ProcessHandle, StdStream(..), createProcess, getPid
  , getProcessExitCode, waitForProcess
  )
import System.Timeout (timeout)

data Input = TerminalInput | IsolatedInput | Feed ByteString
  deriving (Eq, Show)

data InputStatus = NoFeed | Fed | FeedIncomplete | FeedFailed String
  deriving (Eq, Show)

data StdoutMode = Diagnostics | MachineStdout
  deriving (Eq, Show)

data CommandResult = LaunchFailed String | Exited ExitCode Captured
  deriving (Eq, Show)

data Captured = Captured
  { capturedOut :: Stream
  , capturedErr :: Stream
  , completeStdout :: Maybe ByteString
  , inputStatus :: InputStatus
  } deriving (Eq, Show)

data Stream = Stream
  { streamPieces :: [ByteString]       -- ^ Separate pieces have a gap between them.
  , streamImportant :: [ByteString]
  , streamTruncated :: Bool
  , streamEnd :: StreamEnd
  } deriving (Eq, Show)

data StreamEnd = Complete | PipeStillOpen | ReadFailed String
  deriving (Eq, Show)

-- | Prepare an unavailable machine reply for display without showing its
-- records. Keep capture state and the independent stderr diagnostics.
withoutMachineStdout :: CommandResult -> CommandResult
withoutMachineStdout result = case result of
  Exited code output ->
    let stdoutProjection = capturedOut output
    in Exited code output { capturedOut = stdoutProjection { streamPieces = [], streamImportant = [] }
                          , completeStdout = Nothing }
  _ -> result

-- | Nonzero Git readbacks can report human errors on stdout. Check the
-- original reply for record boundaries, but display only already masked,
-- whole diagnostic lines selected by the capture sampler.
failedReadbackDiagnostics :: CommandResult -> CommandResult
failedReadbackDiagnostics result = case result of
  Exited code@(ExitFailure _) output ->
    let stdoutProjection = capturedOut output
        stderrProjection = capturedErr output
        raw = completeStdout output
        candidates
          | Just bytes <- raw, not (B.elem 0 bytes || ":" `B.isPrefixOf` bytes || "\n:" `B.isInfixOf` bytes) =
              filter wholeDiagnostic (streamImportant stdoutProjection)
          | otherwise = []
        emitted = maybe (any (not . B.null) (streamPieces stdoutProjection)) (not . B.null) raw
        noStderr = all (C.all isSpace) (streamPieces stderrProjection ++ streamImportant stderrProjection)
        shown
          | null candidates = ["Unclassified stdout was withheld" | emitted && noStderr]
          | otherwise = candidates
    in Exited code output { capturedOut = stdoutProjection { streamPieces = [C.unlines shown | not (null shown)]
                                                           , streamImportant = [] }
                          , completeStdout = Nothing }
  _ -> withoutMachineStdout result
  where wholeDiagnostic bytes = not (lineGap `B.isInfixOf` bytes) && explicitDiagnostic (C.unpack bytes)

-- | Time for both pipes together once the direct exit has been observed, in microseconds.
drainGrace :: Int
drainGrace = 125000

prefixBytes, suffixBytes, lineBytes, importantLines :: Int
prefixBytes = 4096
suffixBytes = 8192
lineBytes = 512
importantLines = 6

retainedBytes :: Int
retainedBytes = prefixBytes + suffixBytes + lineBytes * importantLines

-- | Give isolated commands a separate session, EOF on fd 0 and no extra inherited
-- descriptors. Terminal input for ordinary Git remains available for its existing prompts.
capture :: Input -> StdoutMode -> CreateProcess -> IO CommandResult
capture = captureWith Nothing

captureMasked :: [ByteString] -> Input -> StdoutMode -> CreateProcess -> IO CommandResult
captureMasked addresses =
  -- The strict overlap in Redactor settles its secret list before either reader starts.
  let !projection = redactor addresses
  in captureWith (Just projection)

captureWith :: Maybe Redactor -> Input -> StdoutMode -> CreateProcess -> IO CommandResult
captureWith projection input mode spec = mask $ \restore -> do
  let isolated = input == IsolatedInput
      run stdinSpec = do
        started <- tryIO $ createProcess spec
          { std_in = stdinSpec, std_out = CreatePipe, std_err = CreatePipe
          , new_session = isolated, close_fds = isolated
          }
        case started of
          Left problem -> return (LaunchFailed (show problem))
          Right (source, Just out, Just err, child) ->
            restore (collect projection mode child out err (inputPipe source)) `finally`
              (retire isolated child `finally` (mapM_ close source `finally` (close out `finally` close err)))
          Right (stdinPipe, out, err, child) -> do
            retire isolated child `finally` mapM_ (mapM_ close) [stdinPipe, out, err]
            return (LaunchFailed "Could not open the command's output pipes")
  case input of
    TerminalInput -> run Inherit
    Feed _ -> run CreatePipe
    IsolatedInput -> do
      opened <- tryIO (openBinaryFile "/dev/null" ReadMode)
      case opened of
        Left problem -> return (LaunchFailed (show problem))
        Right file -> run (UseHandle file) `finally` close file
  where
    inputPipe source = case input of
      Feed bytes -> Just (source, bytes)
      _ -> Nothing

-- | The reader is the only user of its handle while it runs, and records the
-- bytes already read so the deadline can keep them. The owner joins both readers
-- before closing handles. The only blocking reader operation is the pipe read.
collect
  :: Maybe Redactor -> StdoutMode -> ProcessHandle -> Handle -> Handle -> Maybe (Maybe Handle, ByteString)
  -> IO CommandResult
collect projection mode child out err input = case input of
  Nothing -> gather (return NoFeed) (return ()) (return ())
  Just (Nothing, _) -> gather (return FeedIncomplete) (return ()) (return ())
  Just (Just pipe, bytes) -> do
    settlement <- newIORef FeedIncomplete
    withAsync (feed pipe bytes settlement) $ \writer -> do
      link writer
      gather (readIORef settlement) (wait writer) (cancel writer)
  where
    gather settled waitWriter cancelWriter = do
      stdout <- newIORef emptyBuffer
      stderr <- newIORef emptyBuffer
      withAsync (drain projection (mode == MachineStdout) out stdout) $ \outReader ->
        withAsync (drain projection False err stderr) $ \errReader -> do
          link outReader
          link errReader
          code <- directExit
          ended <- timeout drainGrace (waitBoth outReader errReader >> waitWriter)
          case ended of
            Nothing -> cancelWriter >> cancel outReader >> cancel errReader
            Just _ -> return ()
          outBuffer <- readIORef stdout
          errBuffer <- readIORef stderr
          applied <- settled
          let whole
                | mode == MachineStdout && end outBuffer == Complete = Just (B.concat (reverse (chunks outBuffer)))
                | otherwise = Nothing
          return (Exited code (Captured (stream outBuffer) (stream errBuffer) whole applied))
    directExit = getProcessExitCode child >>= maybe (threadDelay 5000 >> directExit) return

-- | With no buffered bytes to flush, cancellation can close a pipe even when
-- another process keeps the read end and never drains it.
feed :: Handle -> ByteString -> IORef InputStatus -> IO ()
feed handle bytes settlement = do
  written <- tryIO ((hSetBuffering handle NoBuffering >> B.hPut handle bytes) `finally` hClose handle)
  writeIORef settlement (either (FeedFailed . show) (const Fed) written)

-- | There is no other waiter. Once getPid returns Nothing the direct child has
-- been reaped. A group number remembered past that point carries no authority.
retire :: Bool -> ProcessHandle -> IO ()
retire isolated child = do
  pid <- getPid child
  forPid pid
  void (waitForProcess child)
  where
    forPid = mapM_ $ \pid -> void $ tryIO $
      (if isolated then signalProcessGroup else signalProcess) sigKILL pid

close :: Handle -> IO ()
close = void . tryIO . hClose

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

data Buffer = Buffer
  { front :: !ByteString
  , back :: !ByteString
  , clipped :: !Bool
  , partialLine :: !PendingLine
  , interesting :: ![(SamplePriority, ByteString)]
  , chunks :: ![ByteString]
  , end :: !StreamEnd
  }

emptyBuffer :: Buffer
emptyBuffer = Buffer B.empty B.empty False emptyLine [] [] PipeStillOpen

data PendingLine = PendingLine !ByteString !ByteString !Bool

emptyLine :: PendingLine
emptyLine = PendingLine B.empty B.empty False

lineHeadBytes :: Int
lineHeadBytes = lineBytes `div` 2

lineGap :: ByteString
lineGap = " [line middle omitted] "

drain :: Maybe Redactor -> Bool -> Handle -> IORef Buffer -> IO ()
drain projection keepAll handle buffer = do
  result <- tryIO (loop projection `finally` close handle)
  modifyIORef' buffer (\s -> s { end = either (ReadFailed . show) (const Complete) result })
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
            }
      writeIORef buffer next
      unless done (loop nextState)

append :: ByteString -> Buffer -> Buffer
append bytes buffer = buffer
  { front = front buffer <> first
  , back = B.copy (B.takeEnd suffixBytes lastBytes)
  , clipped = clipped buffer || B.length lastBytes > suffixBytes
  , partialLine = pending
  , interesting = found
  }
  where
    (first, rest) = B.splitAt (prefixBytes - B.length (front buffer)) bytes
    lastBytes = back buffer <> rest
    (pending, found) = collectLines (partialLine buffer) (interesting buffer) bytes

collectLines :: PendingLine -> [(SamplePriority, ByteString)] -> ByteString -> (PendingLine, [(SamplePriority, ByteString)])
collectLines partial seen bytes =
  let (part, remaining) = C.break (== '\n') bytes
      line = extendLine part partial
  in case B.uncons remaining of
       Nothing -> (line, seen)
       Just (_, next) -> collectLines emptyLine (remember line seen) next

extendLine :: ByteString -> PendingLine -> PendingLine
extendLine fragment (PendingLine beginning ending omitted) =
  PendingLine (B.copy (beginning <> first)) (B.copy (B.takeEnd capacity lastBytes))
    (omitted || B.length lastBytes > capacity)
  where
    capacity = lineBytes - lineHeadBytes
    (first, rest) = B.splitAt (lineHeadBytes - B.length beginning) fragment
    lastBytes = ending <> rest

lineEvidence :: PendingLine -> (ByteString, Maybe SamplePriority)
lineEvidence (PendingLine beginning ending omitted)
  | not omitted = (whole, samplePriority (C.unpack whole))
  | otherwise = (beginning <> lineGap <> lastBytes, max leadingCue endingCue)
  where
    whole = beginning <> ending
    offset = B.length ending - (lineBytes - lineHeadBytes - B.length lineGap)
    lastBytes = B.drop offset ending
    wordByte char = isAlphaNum char || char == '_'
    leadingCue = samplePriority (C.unpack (C.dropWhileEnd wordByte beginning))
    safeEnd
      | wordByte (C.index ending (offset - 1)) = C.dropWhile wordByte lastBytes
      | otherwise = lastBytes
    endingCue
      | diagnosticCue (Nothing, C.unpack safeEnd) = Just DiagnosticSample
      | otherwise = Nothing

-- Protect stronger evidence from later progress. Samples stay newest first
-- so eviction can prefer the oldest peer without changing saved order.
remember :: PendingLine -> [(SamplePriority, ByteString)] -> [(SamplePriority, ByteString)]
remember pending seen = case rank of
  Just priority
    | any ((== line) . snd) seen -> seen
    | length seen < importantLines -> keep priority seen
    | priority >= weakest -> keep priority (reverse (evict (reverse seen)))
  _ -> seen
  where
    (line, rank) = lineEvidence pending
    weakest = minimum (map fst seen)
    keep priority samples = let !bytes = B.copy line in (priority, bytes) : samples
    evict [] = []
    evict (sample : older)
      | fst sample == weakest = older
      | otherwise = sample : evict older

stream :: Buffer -> Stream
stream buffer = Stream
  { streamPieces = filter (not . B.null) $
      if clipped buffer then [front buffer, back buffer] else [front buffer <> back buffer]
  , streamImportant = map snd (reverse (remember (partialLine buffer) (interesting buffer)))
  , streamTruncated = clipped buffer
  , streamEnd = end buffer
  }
