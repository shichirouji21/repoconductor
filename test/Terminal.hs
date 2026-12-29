{-# LANGUAGE OverloadedStrings #-}

-- | Drives a program through a pseudo-terminal.
--
-- There is no plain sleep in here. Every wait is a loop that reads the terminal until a deadline, because a program
-- whose output nobody reads blocks, and a driver that does not read judges an old screen.
module Terminal
  ( Terminal, onTerminal
  , send, waitFor, waitForAll, waitKeySign, waitKeyRead, waitLineRead, quietFor, waitExit, closeTerminal, interrupt
  , echoing, inputModes, ownedProgram, resizeTerminal, masterNonblocking
  , waitAnswered, withholdAnswers, waitRequest, answerWith, readUpTo, readReady, writeAvailable
  , screen, transcript, plain
  ) where

import Control.Exception (IOException, bracket, finally, mask_, onException, try, tryJust)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Internal as B (createAndTrim)
import Data.IORef
import Data.Maybe (isJust)
import Foreign.C.Error (Errno(..), eAGAIN, eWOULDBLOCK, errnoToIOError, getErrno)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTime)
import GHC.Conc (closeFdWith)
import GHC.IO.Exception (IOException(ioe_errno))
import System.Environment (getExecutablePath)
import System.Exit (ExitCode)
import System.IO (Handle, hClose)
import System.Posix.IO (FdOption(NonBlockingRead), closeFd, fdReadBuf, fdToHandle, fdWriteBuf, queryFdOption)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Terminal
import System.Posix.Types (Fd(..), ProcessID)
import System.Process
import System.Timeout (timeout)
import Control.Concurrent (threadWaitRead, threadWaitWrite)
import qualified Data.ByteString.Unsafe as B (unsafeUseAsCStringLen)
import Sandbox (eventually, exitCode)
import Test.Tasty.HUnit

data Terminal = Terminal
  { master  :: Fd
  , closed  :: IORef Bool
  , slave   :: Handle                -- ^ the program's side, held until the end so that its last output is not lost
  , program :: ProcessHandle
  , seen    :: IORef ByteString      -- ^ everything the program wrote
  , asked   :: IORef Int             -- ^ how much of it had been written when the last key was sent
  , searched :: IORef Int            -- ^ how much of it was searched for requests to this terminal
  , requestEnd :: IORef Int          -- ^ where the last request ended
  , withheld :: IORef Bool           -- ^ requests are not answered but kept
  , unanswered :: IORef (Maybe [ByteString])  -- ^ the reports that the last request is waiting for
  }

foreign import ccall unsafe "resize_terminal" resize :: Fd -> CInt -> CInt -> IO CInt

resizeTerminal :: Terminal -> Int -> Int -> IO ()
resizeTerminal terminal rows columns = do
  result <- resize (master terminal) (fromIntegral rows) (fromIntegral columns)
  when (result /= 0) $ getErrno >>= \e -> ioError (errnoToIOError "resize PTY" e Nothing Nothing)

foreign import ccall unsafe "new_terminal" newTerminalPair :: Ptr CInt -> Ptr CInt -> IO CInt

-- | Both ends of a new pseudo-terminal, from one call and never by name. Nobody inherits them unasked. The program's
-- side is a handle, because that is what 'createProcess_' hands over. The handle owns its descriptor: only 'hClose'
-- may close it, any number of times. Closed by its number, it would be closed again when the handle is collected, and
-- the number can belong to somebody else by then.
newTerminal :: IO (Fd, Handle)
newTerminal = alloca $ \one -> alloca $ \other -> do
  status <- newTerminalPair one other
  when (status == -1) $ do
    Errno number <- getErrno
    ioError (errnoToIOError ("a new pseudo-terminal, error " ++ show number) (Errno number) Nothing Nothing)
  masterEnd <- Fd <$> peek one
  slaveEnd <- Fd <$> peek other
  given <- fdToHandle slaveEnd `onException` (closeFd masterEnd `finally` closeFd slaveEnd)
  return (masterEnd, given)

-- | Runs a program with a new pseudo-terminal as its controlling terminal, ends it afterwards. The new process starts as
-- this suite and becomes the program in @launch.c@.
onTerminal :: [(String, String)] -> FilePath -> FilePath -> [String] -> (Terminal -> IO a) -> IO a
onTerminal environment directory executable arguments action =
  bracket start stop $ \terminal -> started terminal >> action terminal `onException` settle terminal
  where
    -- After a failure the program may still have Git at work. Interrupted, it retires that itself. Killed, it could not.
    settle terminal = do
      running <- ownedProgram terminal
      when (isJust running) $ do
        -- Best effort only. A full input queue must not trap cleanup before the timeout.
        _ <- try (writeAvailable terminal "\ETX") :: IO (Either IOException ByteString)
        -- The pump can itself find a broken terminal. Keep the original failure.
        let drain = try (waitExit terminal) :: IO (Either HUnitFailure ExitCode)
        _ <- timeout 6000000 (try (drain >> return ()) :: IO (Either IOException ()))
        return ()
    -- Nothing in here waits. What was opened and started belongs to 'stop' from then on, also when the program never
    -- gets as far as its terminal.
    start = do
      self <- getExecutablePath
      (masterEnd, slaveEnd) <- newTerminal
      (do -- Unlike 'createProcess' this leaves the handle open. Once the process is there, nothing in here can fail.
          (_, _, _, handle) <- createProcess_ "onTerminal" (proc self ("--exec-on-terminal" : executable : arguments))
            { cwd = Just directory, env = Just environment, std_in = UseHandle slaveEnd
            , close_fds = True, new_session = True }
          Terminal masterEnd <$> newIORef False <*> pure slaveEnd <*> pure handle
            <*> newIORef "" <*> newIORef 0 <*> newIORef 0 <*> newIORef 0 <*> newIORef False <*> newIORef Nothing)
        `onException` (closeFd masterEnd `finally` hClose slaveEnd)
    started terminal =
      waitOn terminal "the program to start on its terminal" (not . B.null <$> readIORef (seen terminal))
    stop terminal = do
      ownedProgram terminal >>= mapM_ (\pid -> try (signalProcess sigKILL pid) :: IO (Either IOException ()))
      -- In this order: on macOS a program that leads its terminal's session does not finish ending before its output
      -- is read or the terminal is gone. And whoever closes the program's side last waits there for the output to be
      -- read, about 0.6 seconds, and then throws it away. This thread is the only reader, so it closes that side only
      -- here, where nobody reads any more.
      (closeTerminal terminal `finally` hClose (slave terminal))
        `finally` waitForProcess (program terminal)

-- | The program's process id for as long as the program has not been waited for. After that the number can belong to
-- anyone. The driver is the only one who waits, and it does so in one thread.
ownedProgram :: Terminal -> IO (Maybe ProcessID)
ownedProgram = getPid . program

closeOnce :: IORef Bool -> Fd -> IO ()
closeOnce done end = mask_ $ do
  already <- readIORef done
  unless already $ writeIORef done True >> closeFdWith closeFd end

wouldBlock :: IOException -> Maybe ()
wouldBlock problem
  | (Errno <$> ioe_errno problem) `elem` [Just eAGAIN, Just eWOULDBLOCK] = Just ()
  | otherwise = Nothing

-- | Reads what is there, waiting up to the given number of milliseconds for something to come.
pump :: Terminal -> Double -> IO ()
pump terminal = readSome terminal 65536

readSome :: Terminal -> Int -> Double -> IO ()
readSome terminal most milliseconds = do
  isClosed <- readIORef (closed terminal)
  unless isClosed $ do
    ready <- timeout (max 1 (round (milliseconds * 1000))) (threadWaitRead (master terminal))
    when (isJust ready) $ readReady terminal most

-- A timed-out wait may have left an event in a batch that is still being
-- delivered. The bytes may already have been read by a later pump.
readReady :: Terminal -> Int -> IO ()
readReady terminal most = do
  ensureOpen terminal
  chunk <- tryJust wouldBlock (B.createAndTrim most (\buffer -> fromIntegral <$> fdReadBuf (master terminal) (castPtr buffer) (fromIntegral most)))
  case chunk of
    Right bytes -> modifyIORef' (seen terminal) (<> bytes) >> serve terminal
    Left ()     -> return ()

-- ---------------------------------------------------------------------------
-- What a terminal answers

data Asked = NoRequest | Unfinished | Request [ByteString] Int

-- | The one request this terminal knows, if the text begins with it: save the cursor, move it to a place and ask where
-- it is, any number of times, put it back. With it come the reports, one for each time, and its length. Anything else
-- is output like any other.
requestAt :: ByteString -> Asked
requestAt text
  | text `B.isPrefixOf` "\ESC7" = Unfinished
  | Just body <- B.stripPrefix "\ESC7" text = case B.breakSubstring "\ESC8" body of
      (moves, end)
        | not (B.null end) -> maybe NoRequest (\reports -> Request reports (B.length moves + 4)) (reportsFor moves)
        | B.length body < 2000 && C.all (`elem` ("\ESC[0123456789;Hn" :: String)) body -> Unfinished
      _ -> NoRequest
  | otherwise = NoRequest
  where
    reportsFor moves
      | B.null moves = Nothing
      | otherwise = go moves
    go "" = Just []
    go moves = do
      (row, more) <- B.stripPrefix "\ESC[" moves >>= number
      (column, rest) <- B.stripPrefix ";" more >>= number
      following <- B.stripPrefix "H\ESC[6n" rest
      (("\ESC[" <> row <> ";" <> column <> "R") :) <$> go following
    number digits = case C.span (`elem` ("0123456789" :: String)) digits of
      ("", _) -> Nothing
      found   -> Just found

-- | Answers the requests in what was read, in order, unless a test withholds that.
serve :: Terminal -> IO ()
serve terminal = do
  text <- readIORef (seen terminal)
  from <- readIORef (searched terminal)
  let (before, rest) = C.break (== '\ESC') (B.drop from text)
      at = from + B.length before
  if B.null rest then writeIORef (searched terminal) at else case requestAt rest of
    Unfinished -> writeIORef (searched terminal) at
    NoRequest -> writeIORef (searched terminal) (at + 1) >> serve terminal
    Request reports size -> do
      writeIORef (searched terminal) (at + size)
      writeIORef (requestEnd terminal) (at + size)
      kept <- readIORef (withheld terminal)
      writeIORef (unanswered terminal) (if kept then Just reports else Nothing)
      unless kept $ answerWith terminal (B.concat reports)
      serve terminal

-- | Sends what is not a key of the user, such as an answer.
answerWith :: Terminal -> ByteString -> IO ()
answerWith = writeAll

-- | From now on requests are answered or kept.
withholdAnswers :: Terminal -> Bool -> IO ()
withholdAnswers terminal = writeIORef (withheld terminal)

-- | Waits for a request that is kept, and returns the reports that would answer it.
waitRequest :: Terminal -> IO [ByteString]
waitRequest terminal = do
  waitOn terminal "a request to the terminal" (isJust <$> readIORef (unanswered terminal))
  reports <- readIORef (unanswered terminal)
  writeIORef (unanswered terminal) Nothing
  return (concat reports)

-- | Waits until a request that came after the last key has been answered: from then on a key counts.
waitAnswered :: Terminal -> IO ()
waitAnswered terminal = waitOn terminal "a request that is answered" $ do
  end <- readIORef (requestEnd terminal)
  key <- readIORef (asked terminal)
  open <- readIORef (unanswered terminal)
  return (end > key && not (isJust open))

-- | Reads single bytes until the output ends with the text. What follows stays unread.
readUpTo :: Terminal -> ByteString -> IO ()
readUpTo terminal text = getMonotonicTime >>= go
  where
    go start = do
      have <- readIORef (seen terminal)
      unless (text `B.isSuffixOf` have) $ do
        now <- getMonotonicTime
        when (now - start > deadlineSeconds) $
          assertFailure ("waited in vain to read up to " ++ show text ++ "; the terminal ends with:\n" ++ C.unpack (C.takeEnd 3000 (plain have)))
        readSome terminal 1 1 >> go start

deadlineSeconds :: Double
deadlineSeconds = 30

waitOn :: Terminal -> String -> IO Bool -> IO ()
waitOn terminal what condition = getMonotonicTime >>= go
  where
    go start = do
      holds <- condition
      unless holds $ do
        now <- getMonotonicTime
        ended <- exitCode (program terminal)
        pump terminal 0.5
        -- A program that has ended says nothing more; what it said last has just been read.
        satisfiedAtExit <- if isJust ended then readToTheEnd terminal >> condition else return False
        unless satisfiedAtExit $ do
          when (isJust ended || now - start > deadlineSeconds) $ do
            text <- readIORef (seen terminal)
            assertFailure ((if isJust ended then "the program ended before " else "waited in vain for ") ++ what
              ++ "; the terminal ends with:\n" ++ C.unpack (C.takeEnd 3000 (plain text)))
          go start

-- | Waits for text the program writes after the last key that was sent.
waitFor :: Terminal -> ByteString -> IO ()
waitFor terminal text = waitForAll terminal [text]

waitForAll :: Terminal -> [ByteString] -> IO ()
waitForAll terminal texts = waitOn terminal (show texts) $ do
  text <- readIORef (seen terminal)
  from <- readIORef (asked terminal)
  let fresh = plain (B.drop from text)
  return (all (`B.isInfixOf` fresh) texts)

-- | Waits until the program reads a single key. Echo goes off last, also where earlier input is discarded, so from
-- then on a key counts. To be called after the prompt has appeared: an earlier read had echo off, too.
waitKeySign :: Terminal -> IO ()
waitKeySign terminal = waitOn terminal "a read of a single key" (not <$> echoing terminal)

-- | Whether the terminal shows what is typed, at this moment.
echoing :: Terminal -> IO Bool
echoing terminal = terminalMode EnableEcho <$> getTerminalAttributes (master terminal)

-- | ECHO and ICANON, as seen by the driver.
inputModes :: Terminal -> IO (Bool, Bool)
inputModes terminal = do
  attrs <- getTerminalAttributes (master terminal)
  return (terminalMode EnableEcho attrs, terminalMode ProcessInput attrs)

-- | Waits for a single key and reads what the program wrote before to its end.
waitKeyRead :: Terminal -> IO ()
waitKeyRead terminal = waitKeySign terminal >> readToTheEnd terminal

-- | Waits until the program reads a line.
waitLineRead :: Terminal -> IO ()
waitLineRead terminal = do
  waitOn terminal "a read of a line" $ do
    attributes <- getTerminalAttributes (master terminal)
    return (terminalMode EnableEcho attributes && terminalMode ProcessInput attributes)
  readToTheEnd terminal

-- | A terminal's mode can be seen before the last bytes in front of it are read. When the program waits for input,
-- everything it had to say is written; without this a screen may lack its last line.
readToTheEnd :: Terminal -> IO ()
readToTheEnd terminal = do
  before <- B.length <$> readIORef (seen terminal)
  pump terminal 5
  after <- B.length <$> readIORef (seen terminal)
  unless (before == after) (readToTheEnd terminal)

send :: Terminal -> ByteString -> IO ()
send terminal keys = do
  text <- readIORef (seen terminal)
  writeIORef (asked terminal) (B.length text)
  writeAll terminal keys

ensureOpen :: Terminal -> IO ()
ensureOpen terminal = do
  gone <- readIORef (closed terminal)
  when gone (fail "the test terminal has been closed")

masterNonblocking :: Terminal -> IO Bool
masterNonblocking terminal = ensureOpen terminal >> queryFdOption (master terminal) NonBlockingRead

-- Return exactly the unwritten suffix at the first refusal. A short write
-- has already delivered a prefix, a would-block error has delivered nothing.
writeAvailable :: Terminal -> ByteString -> IO ByteString
writeAvailable terminal bytes
  | B.null bytes = return bytes
  | otherwise = do
      ensureOpen terminal
      wrote <- tryJust wouldBlock $ B.unsafeUseAsCStringLen bytes $ \(buffer, size) ->
        fdWriteBuf (master terminal) (castPtr buffer) (fromIntegral size)
      case wrote of
        Left () -> return bytes
        Right 0 -> fail "no progress writing to the test terminal"
        Right n -> writeAvailable terminal (B.drop (fromIntegral n) bytes)

writeAll :: Terminal -> ByteString -> IO ()
writeAll terminal bytes = do
  rest <- writeAvailable terminal bytes
  unless (B.null rest) $ threadWaitWrite (master terminal) >> writeAll terminal rest

-- | Reads for the given time; for statements that something does not happen.
quietFor :: Terminal -> Double -> IO ()
quietFor terminal milliseconds = getMonotonicTime >>= go
  where
    go start = do
      now <- getMonotonicTime
      let left = milliseconds - (now - start) * 1000
      when (left > 0) $ pump terminal left >> go start

waitExit :: Terminal -> IO ExitCode
waitExit terminal = eventually "the end of the program" $ do
  pump terminal 5
  exitCode (program terminal)

-- | Closes the driver's end, as a terminal window that is closed.
closeTerminal :: Terminal -> IO ()
closeTerminal terminal = closeOnce (closed terminal) (master terminal)

-- | Types Ctrl-C: the terminal sends the interrupt to every process in its foreground.
interrupt :: Terminal -> IO ()
interrupt terminal = send terminal "\ETX"

transcript :: Terminal -> IO ByteString
transcript = readIORef . seen

-- | What the program has written since it last cleared the screen. The dashboard moves the cursor in no other way.
screen :: Terminal -> IO ByteString
screen terminal = plain . snd . B.breakEnd (== 0) . marked <$> readIORef (seen terminal)
  where
    marked = B.intercalate "\0" . pieces
    pieces text = case B.breakSubstring "\ESC[2J\ESC[H" text of
      (before, rest) | B.null rest -> [before]
                     | otherwise   -> before : pieces (B.drop 7 rest)

-- | Text without colours, carriage returns and requests to the terminal, which show nothing.
plain :: ByteString -> ByteString
plain text = case C.break (== '\ESC') text of
  (before, rest)
    | B.null rest -> clean before
    | Request _ size <- requestAt rest -> clean before <> plain (B.drop size rest)
    | "\ESC[" `B.isPrefixOf` rest, (_, final) <- C.span (`elem` ("0123456789;" :: String)) (B.drop 2 rest)
    , Just ('m', more) <- C.uncons final -> clean before <> plain more
    | otherwise -> clean before <> "\ESC" <> plain (B.drop 1 rest)
  where clean = C.filter (/= '\r')
