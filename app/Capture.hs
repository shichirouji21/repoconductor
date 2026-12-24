{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The direct child determines the exit status. Its pipes may belong to other processes by then.
module Capture
  ( Input(..), InputStatus(..), StdoutMode(..), CommandResult(..), Captured(..), Stream(..), StreamEnd(..)
  , LineSample(..), MachineFormat(..), streamImportant, streamDisplayPieces, streamExtraSamples, streamKnownLines
  , capture, captureMasked, machineFailureDiagnostics, retainedBytes, drainGrace
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, link, wait, waitBoth, withAsync)
import Control.Exception (IOException, finally, mask, try, uninterruptibleMask_)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import DiagnosticEvidence (SamplePriority(DiagnosticSample), conventionalCue, diagnosticCue, evidenceText, explicitDiagnostic,
                           samplePriority, standaloneConventional, toolDiagnosticContext)
import GHC.Clock (getMonotonicTimeNSec)
import System.Exit (ExitCode(..))
import Publish.Diagnostic (Redactor, redact, redactor)
import System.IO (BufferMode(NoBuffering), Handle, IOMode(ReadMode), hClose, hSetBuffering, openBinaryFile)
import System.Posix.Signals (sigKILL, sigTERM, signalProcess, signalProcessGroup)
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
  if isolated
    then getPid child >>= mapM_ (\pid -> void (tryIO (signalProcessGroup sigKILL pid)))
    else uninterruptibleMask_ (getPid child >>= mapM_ letGitFinish)
  void (waitForProcess child)
  where
    letGitFinish pid = do
      void (tryIO (signalProcess sigTERM pid))
      start <- getMonotonicTimeNSec
      let deadline = start + fromIntegral cancellationGrace * 1000
          await = do
            ended <- getProcessExitCode child
            case ended of
              Just _ -> return ()
              Nothing -> do
                now <- getMonotonicTimeNSec
                if now < deadline
                  then threadDelay 5000 >> await
                  else getPid child >>= mapM_ (\owned -> void (tryIO (signalProcess sigKILL owned)))
      await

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
