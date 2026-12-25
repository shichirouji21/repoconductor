{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Drives a program through a pseudo-terminal.
--
-- There is no plain sleep in here. Every wait is a loop that reads the terminal until a deadline, because a program
-- whose output nobody reads blocks, and a driver that does not read judges an old screen.
module Terminal
  ( Terminal, onTerminal, execOnTerminal
  , send, waitFor, waitForAll, waitKeySign, waitKeyRead, waitLineRead, quietFor, waitExit, closeTerminal, interrupt
  , echoing, ownedProgram
  , screen, transcript, plain
  ) where

import Control.Exception (IOException, bracket, onException, try)
import Control.Monad (forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Internal as B (createAndTrim)
import Data.IORef
import Data.Maybe (isJust)
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTime)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode)
import System.Posix.IO (FdOption(CloseOnExec), OpenMode(ReadWrite), closeFd, defaultFileFlags, fdReadBuf, fdWriteBuf, openFd, setFdOption)
import System.Posix.Process (executeFile)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Terminal
import System.Posix.Types (Fd(..), ProcessID)
import System.Process
import System.Timeout (timeout)
import Control.Concurrent (threadWaitRead)
import qualified Data.ByteString.Unsafe as B (unsafeUseAsCStringLen)
import Sandbox (eventually)
import Test.Tasty.HUnit

data Terminal = Terminal
  { master  :: Fd
  , closed  :: IORef Bool
  , slave   :: Fd                    -- ^ this end's own hold on the program's side, until the program has started
  , letGone :: IORef Bool
  , program :: ProcessHandle
  , seen    :: IORef ByteString      -- ^ everything the program wrote
  , asked   :: IORef Int             -- ^ how much of it had been written when the last key was sent
  }

-- | Runs a program with a new pseudo-terminal as its controlling terminal, ends it afterwards.
onTerminal :: [(String, String)] -> FilePath -> FilePath -> [String] -> (Terminal -> IO a) -> IO a
onTerminal environment directory executable arguments action =
  bracket start stop $ \terminal -> started terminal >> action terminal
  where
    -- Nothing in here waits. What was opened and started belongs to 'stop' from then on, also when the program never
    -- gets as far as its terminal.
    start = do
      (masterEnd, slaveEnd) <- openPseudoTerminal
      (do -- A program that another test starts at this moment must not keep the terminal open.
          forM_ [masterEnd, slaveEnd] $ \end -> setFdOption end CloseOnExec True
          name <- getSlaveTerminalName masterEnd
          self <- getExecutablePath
          (_, _, _, handle) <- createProcess (proc self ("--exec-on-terminal" : name : executable : arguments))
            { cwd = Just directory, env = Just environment, close_fds = True, new_session = True }
          Terminal masterEnd <$> newIORef False <*> pure slaveEnd <*> newIORef False <*> pure handle
            <*> newIORef "" <*> newIORef 0)
        `onException` (closeFd slaveEnd >> closeFd masterEnd)
    started terminal = do
      -- This end stays open until the program has its own, so that the terminal does not count as closed.
      waitOn terminal "the program to start on its terminal" (not . B.null <$> readIORef (seen terminal))
      closeOnce (letGone terminal) (slave terminal)
    stop terminal = do
      ownedProgram terminal >>= mapM_ (\pid -> try (signalProcess sigKILL pid) :: IO (Either IOException ()))
      -- In this order: on macOS a program that leads its terminal's session does not finish ending before its output
      -- is read or the terminal is gone.
      closeOnce (letGone terminal) (slave terminal)
      closeTerminal terminal
      () <$ waitForProcess (program terminal)

-- | The program's process id for as long as the program has not been waited for. After that the number can belong to
-- anyone. The driver is the only one who waits, and it does so in one thread.
ownedProgram :: Terminal -> IO (Maybe ProcessID)
ownedProgram = getPid . program

closeOnce :: IORef Bool -> Fd -> IO ()
closeOnce done end = do
  already <- readIORef done
  unless already $ writeIORef done True >> closeFd end

foreign import ccall unsafe "login_tty" c_login_tty :: CInt -> IO CInt

-- | The other half of 'onTerminal', run in the new process: makes the terminal its own and becomes the program.
execOnTerminal :: [String] -> IO ()
execOnTerminal (name : executable : arguments) = do
  Fd terminal <- openFd name ReadWrite defaultFileFlags
  result <- c_login_tty terminal
  when (result /= 0) $ ioError (userError "login_tty failed")
  putStrLn "[terminal ready]"
  executeFile executable False arguments Nothing
execOnTerminal _ = ioError (userError "usage: --exec-on-terminal TERMINAL PROGRAM ARGUMENTS")

-- | Reads what is there, waiting up to the given number of milliseconds for something to come.
pump :: Terminal -> Double -> IO ()
pump terminal milliseconds = do
  isClosed <- readIORef (closed terminal)
  unless isClosed $ do
    ready <- timeout (max 1 (round (milliseconds * 1000))) (threadWaitRead (master terminal))
    when (isJust ready) $ do
      chunk <- try (B.createAndTrim 65536 (\buffer -> fromIntegral <$> fdReadBuf (master terminal) (castPtr buffer) 65536))
      case chunk :: Either IOException ByteString of
        Right bytes -> modifyIORef' (seen terminal) (<> bytes)
        Left _      -> return ()

deadlineSeconds :: Double
deadlineSeconds = 30

waitOn :: Terminal -> String -> IO Bool -> IO ()
waitOn terminal what condition = getMonotonicTime >>= go
  where
    go start = do
      holds <- condition
      unless holds $ do
        now <- getMonotonicTime
        ended <- getProcessExitCode (program terminal)
        pump terminal 0.5
        -- A program that has ended says nothing more; what it said last has just been read.
        finally <- if isJust ended then readToTheEnd terminal >> condition else return False
        unless finally $ do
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

-- | The same, and what the program wrote before is read to its end.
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
  go keys
  where
    go bytes = unless (B.null bytes) $ do
      count <- B.unsafeUseAsCStringLen bytes (\(buffer, size) -> fdWriteBuf (master terminal) (castPtr buffer) (fromIntegral size))
      go (B.drop (fromIntegral count) bytes)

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
  getProcessExitCode (program terminal)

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

-- | Text without colours and carriage returns.
plain :: ByteString -> ByteString
plain text = case C.break (== '\ESC') text of
  (before, rest)
    | B.null rest -> clean before
    | "\ESC[" `B.isPrefixOf` rest, (_, final) <- C.span (`elem` ("0123456789;" :: String)) (B.drop 2 rest)
    , Just ('m', more) <- C.uncons final -> clean before <> plain more
    | otherwise -> clean before <> "\ESC" <> plain (B.drop 1 rest)
  where clean = C.filter (/= '\r')
