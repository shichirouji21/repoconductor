{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The direct child determines the exit status. Its pipes may belong to other processes by then.
module Capture
  ( Input(..), StdoutMode(..), CommandResult(..), Captured(..), Stream(..), StreamEnd(..)
  , capture, retainedBytes, drainGrace
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, link, waitBoth, withAsync)
import Control.Exception (IOException, finally, mask, try)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import System.Exit (ExitCode)
import System.IO (Handle, IOMode(ReadMode), hClose, openBinaryFile)
import System.Posix.Signals (sigKILL, signalProcess, signalProcessGroup)
import System.Process
  ( CreateProcess(..), ProcessHandle, StdStream(..), createProcess, getPid
  , getProcessExitCode, waitForProcess
  )
import System.Timeout (timeout)

data Input = TerminalInput | IsolatedInput
  deriving (Eq, Show)

data StdoutMode = Diagnostics | MachineStdout
  deriving (Eq, Show)

data CommandResult = LaunchFailed String | Exited ExitCode Captured
  deriving (Eq, Show)

data Captured = Captured
  { capturedOut :: Stream
  , capturedErr :: Stream
  , completeStdout :: Maybe ByteString
  } deriving (Eq, Show)

data Stream = Stream
  { streamPieces :: [ByteString]       -- ^ Separate pieces have a gap between them.
  , streamImportant :: [ByteString]
  , streamTruncated :: Bool
  , streamEnd :: StreamEnd
  } deriving (Eq, Show)

data StreamEnd = Complete | PipeStillOpen | ReadFailed String
  deriving (Eq, Show)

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
capture input mode spec = mask $ \restore -> do
  let isolated = input == IsolatedInput
      run stdinSpec = do
        started <- tryIO $ createProcess spec
          { std_in = stdinSpec, std_out = CreatePipe, std_err = CreatePipe
          , new_session = isolated, close_fds = isolated
          }
        case started of
          Left problem -> return (LaunchFailed (show problem))
          Right (_, Just out, Just err, child) ->
            restore (collect mode child out err) `finally`
              (retire isolated child `finally` (close out `finally` close err))
          Right (stdinPipe, out, err, child) -> do
            retire isolated child `finally` mapM_ (mapM_ close) [stdinPipe, out, err]
            return (LaunchFailed "Could not open the command's output pipes")
  case input of
    TerminalInput -> run Inherit
    IsolatedInput -> do
      opened <- tryIO (openBinaryFile "/dev/null" ReadMode)
      case opened of
        Left problem -> return (LaunchFailed (show problem))
        Right file -> run (UseHandle file) `finally` close file

-- | The reader is the only user of its handle while it runs, and records the
-- bytes already read so the deadline can keep them. The owner joins both readers
-- before closing handles. The only blocking reader operation is the pipe read.
collect :: StdoutMode -> ProcessHandle -> Handle -> Handle -> IO CommandResult
collect mode child out err = do
  stdout <- newIORef emptyBuffer
  stderr <- newIORef emptyBuffer
  withAsync (drain (mode == MachineStdout) out stdout) $ \outReader ->
    withAsync (drain False err stderr) $ \errReader -> do
      link outReader
      link errReader
      code <- directExit
      ended <- timeout drainGrace (waitBoth outReader errReader)
      case ended of
        Nothing -> cancel outReader >> cancel errReader
        Just _ -> return ()
      outBuffer <- readIORef stdout
      errBuffer <- readIORef stderr
      let whole
            | mode == MachineStdout && end outBuffer == Complete = Just (B.concat (reverse (chunks outBuffer)))
            | otherwise = Nothing
      return (Exited code (Captured (stream outBuffer) (stream errBuffer) whole))
  where
    directExit = getProcessExitCode child >>= maybe (threadDelay 5000 >> directExit) return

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
  , partialLine :: !ByteString
  , interesting :: ![ByteString]
  , chunks :: ![ByteString]
  , end :: !StreamEnd
  }

emptyBuffer :: Buffer
emptyBuffer = Buffer B.empty B.empty False B.empty [] [] PipeStillOpen

drain :: Bool -> Handle -> IORef Buffer -> IO ()
drain keepAll handle buffer = do
  result <- tryIO (loop `finally` close handle)
  modifyIORef' buffer (\s -> s { end = either (ReadFailed . show) (const Complete) result })
  where
    loop = do
      bytes <- B.hGetSome handle 8192
      unless (B.null bytes) $ do
        current <- readIORef buffer
        let !next = append keepAll bytes current
        writeIORef buffer next
        loop

append :: Bool -> ByteString -> Buffer -> Buffer
append keepAll bytes buffer = buffer
  { front = front buffer <> first
  , back = B.copy (B.takeEnd suffixBytes lastBytes)
  , clipped = clipped buffer || B.length lastBytes > suffixBytes
  , partialLine = pending
  , interesting = found
  , chunks = if keepAll then bytes : chunks buffer else []
  }
  where
    (first, rest) = B.splitAt (prefixBytes - B.length (front buffer)) bytes
    lastBytes = back buffer <> rest
    (pending, found) = collectLines (partialLine buffer) (interesting buffer) bytes

collectLines :: ByteString -> [ByteString] -> ByteString -> (ByteString, [ByteString])
collectLines partial seen bytes =
  let (part, remaining) = C.break (== '\n') bytes
      line = partial <> B.take (lineBytes - B.length partial) part
  in case B.uncons remaining of
       Nothing -> (B.copy line, seen)
       Just (_, next) -> collectLines B.empty (remember line seen) next

remember :: ByteString -> [ByteString] -> [ByteString]
remember line seen
  | any (`B.isPrefixOf` lower) ["fatal:", "error:", "conflict", "nothing to commit", "!"]
  = if line `elem` seen then seen else B.copy line : take (importantLines - 1) seen
  | otherwise = seen
  where lower = C.map toLower (C.dropWhile (== ' ') line)

stream :: Buffer -> Stream
stream buffer = Stream
  { streamPieces = filter (not . B.null) $
      if clipped buffer then [front buffer, back buffer] else [front buffer <> back buffer]
  , streamImportant = reverse (remember (partialLine buffer) (interesting buffer))
  , streamTruncated = clipped buffer
  , streamEnd = end buffer
  }
