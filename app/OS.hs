{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module OS
  ( getSingleChar, getFreshKey, getKeyAtQuestion, getConfigPath, terminalSize, withTerminalModes, whileBusy
  , Modes(..), keepingModes
  , Presence(..), pathPresence, sameDirectory
#ifndef mingw32_HOST_OS
  , getAcknowledgedKey, Received, nothingReceived, receive, acknowledges, placesFor, drawPlaces
#endif
  ) where

import Control.Exception (IOException, SomeException, bracket, mask, onException, throwIO, try)
import Control.Monad (forM_)
import Data.List (intercalate)
import System.FilePath ((</>))
import System.IO (BufferMode(NoBuffering), hFlush, hGetBuffering, hPutStrLn, hSetBuffering, stderr, stdin, stdout)

#ifdef mingw32_HOST_OS
import Control.Exception (bracket_)
import Foreign.C.Types (CInt(..))
import System.Directory (canonicalizePath, doesPathExist)
import System.Environment (getEnv)
foreign import ccall unsafe "conio.h getch" c_getch :: IO CInt
foreign import ccall unsafe "conio.h kbhit" c_kbhit :: IO CInt

getSingleChar :: IO Char
getSingleChar = withNoBuffering $
  bracket_ hideCursor showCursor $
    toEnum . fromEnum <$> c_getch
  where
    hideCursor = putStr "\ESC[?25l" >> hFlush stdout
    showCursor = putStr "\ESC[?25h" >> hFlush stdout

getFreshKey :: IO (Maybe Char)
getFreshKey = hFlush stdout >> discardWaiting >> Just <$> getSingleChar
  where
    discardWaiting = do
      waiting <- c_kbhit
      if waiting == 0 then return () else c_getch >> discardWaiting
#else
import Control.Concurrent (threadWaitRead)
import Control.Monad (replicateM_)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isDigit)
import Data.Word (Word8)
import Foreign.C.Error (eNOENT, eNOTDIR, Errno(..))
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (Ptr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Storable (peek)
import GHC.IO.Exception (IOException(ioe_errno))
import System.Directory (getHomeDirectory)
import System.IO (IOMode(ReadMode), hGetBufNonBlocking, withBinaryFile)
import System.Posix.Files (deviceID, fileID, getFileStatus, getSymbolicLinkStatus)
import System.Posix.IO (fdReadBuf, stdInput)
import System.Posix.Terminal (QueueSelector(InputQueue), TerminalAttributes, TerminalMode(EnableEcho, ProcessInput), TerminalState(Immediately, WhenFlushed), discardData, getTerminalAttributes, setTerminalAttributes, withoutMode)
import System.Timeout (timeout)

getSingleChar :: IO Char
getSingleChar = withNoBuffering $
  bracket
    (getTerminalAttributes stdInput)
    (\attrs -> setTerminalAttributes stdInput attrs Immediately)
    (\attrs -> do
      setTerminalAttributes stdInput (oneKeyUnseen attrs) Immediately
      getChar)

oneKeyUnseen :: TerminalAttributes -> TerminalAttributes
oneKeyUnseen attrs = withoutMode (withoutMode attrs ProcessInput) EnableEcho

-- | Read one key that was pressed after everything written so far had reached the terminal; Nothing at the end of
-- input. For questions that earlier typing must not answer.
--
-- On Linux this promises less: a pseudo-terminal's output counts as sent once it is written, so a key can count that
-- was pressed before the terminal read the last output. Where that matters, 'getKeyAtQuestion' asks the terminal.
--
-- Input can wait in two places: in the program's own buffer, where an earlier read may have taken more than it
-- needed, and in the terminal's queue. The buffer is emptied first. Then one call waits until the output is written,
-- empties the queue and turns echo off. So once echo is off nothing is discarded any more, and a key counts. That
-- the terminal stops waiting for whole lines is no such sign: it happens earlier. The key is read past the buffer.
--
-- A key can send several bytes. They belong to it, so none is left for the next read: a letter outside ASCII arrives as
-- a replacement character, and a key that sends an escape sequence as the escape alone.
getFreshKey :: IO (Maybe Char)
getFreshKey = do
  hFlush stdout
  withNoBuffering $
    bracket
      (getTerminalAttributes stdInput)
      (\attrs -> setTerminalAttributes stdInput attrs Immediately)
      (\attrs -> do
        emptyInputBuffer
        setTerminalAttributes stdInput (oneKeyUnseen attrs) WhenFlushed
        readKey)

emptyInputBuffer :: IO ()
emptyInputBuffer = do
  count <- allocaBytes 4096 (\buffer -> hGetBufNonBlocking stdin buffer 4096)
  if count > 0 then emptyInputBuffer else return ()

-- | One key, read past the program's buffer.
readKey :: IO (Maybe Char)
readKey = do
  first <- readByte
  case first of
    Nothing -> return Nothing
    Just byte
      | byte == 0x1b -> discardData stdInput InputQueue >> return (Just '\ESC')
      | byte >= 0x80 -> do
          replicateM_ (continuationBytes byte) (timeout 100000 readByte)
          return (Just '\xfffd')
      | otherwise    -> return (Just (toEnum (fromEnum byte)))
  where
    continuationBytes :: Word8 -> Int
    continuationBytes lead
      | lead >= 0xf0 = 3
      | lead >= 0xe0 = 2
      | lead >= 0xc0 = 1
      | otherwise    = 0

readByte :: IO (Maybe Word8)
readByte = do
  result <- try $ alloca $ \byte -> do
    threadWaitRead stdInput
    count <- fdReadBuf stdInput byte 1
    if count == 0 then return Nothing else Just <$> peek byte
  return (either (const Nothing :: IOException -> Maybe Word8) id result)

-- | Writes a question and reads one key that was pressed after the terminal had received it, also where the system does
-- not say when that is. Left names the reason why no key can count; then nothing may be taken for an answer.
--
-- After the question the terminal is asked to move the cursor to a row of random places and to report each. A terminal
-- works through its input in order, so its answer comes after the question was received, and after every key that it had
-- sent before. Nothing typed earlier can contain the row, and no answer to an earlier question fits. All input up to
-- the last report is thrown away. The answer is no consent, only the key after it is.
--
-- That the terminal received the question does not mean that somebody saw it. A program between, such as tmux, answers
-- for itself.
--
-- An answer can still be on its way when this gives up or is interrupted. No later question accepts it, and what has
-- arrived is thrown away. The rest can show up as text where the next input is read, also in the shell.
getAcknowledgedKey :: IO () -> IO (Either String (Maybe Char))
getAcknowledgedKey write = do
  hFlush stdout
  withNoBuffering $
    bracket
      (getTerminalAttributes stdInput)
      (\attrs -> setTerminalAttributes stdInput attrs Immediately)
      (\attrs -> do
        emptyInputBuffer
        setTerminalAttributes stdInput (oneKeyUnseen attrs) Immediately
        write
        hFlush stdout
        terminalSize >>= drawPlaces "/dev/urandom" >>= either (return . Left) ask)
  where
    ask places = do
      answered <- (putStr (request places) >> hFlush stdout >> timeout 10000000 (await places nothingReceived))
        `onException` discard
      case answered of
        Just True  -> Right <$> readKey
        Just False -> return (Right Nothing)
        Nothing    -> discard >> return (Left "the terminal did not answer")

    -- The terminal can be gone by now.
    discard = () <$ (try (discardData stdInput InputQueue) :: IO (Either IOException ()))

    -- Save the cursor, move it and ask where it is, again and again, and put it back.
    request places = "\ESC7" ++ concat ["\ESC[" ++ show row ++ ";" ++ show column ++ "H\ESC[6n" | (row, column) <- places] ++ "\ESC8"

    await places received = readByte >>= maybe (return False) (\byte ->
      let now = receive (length places) received byte
      in if places `acknowledges` now then return True else await places now)

-- | A place on the screen, row and column, counted from 1.
type Place = (Int, Int)

-- | New places for one question in a terminal of this size, from a source of random bytes.
drawPlaces :: FilePath -> Maybe (Int, Int) -> IO (Either String [Place])
drawPlaces source size = case size >>= placesFor of
  Nothing -> return (Left "the size of the terminal is unknown or too small")
  Just (count, toPlace) -> do
    drawn <- try (withBinaryFile source ReadMode (\file -> B.hGet file (8 * count))) :: IO (Either IOException B.ByteString)
    return $ case drawn of
      Right bytes | B.length bytes == 8 * count ->
        Right [toPlace (B.foldl' (\number byte -> number * 256 + toInteger byte) 0 (B.take 8 (B.drop (8 * n) bytes))) | n <- [0 .. count - 1]]
      _ -> Left "the system gave no random numbers"

-- | How many places a question needs in a terminal of this width and height, so that there are at least 2^128 rows of
-- them, and the place that belongs to a number. The first line is left out: some terminals send a function key with
-- a modifier in the form of a report from there.
placesFor :: (Int, Int) -> Maybe (Int, Integer -> Place)
placesFor (columns, rows)
  | columns < 1 || rows < 2 || choices < 16 = Nothing
  | otherwise = Just (length (takeWhile (< 2 ^ (128 :: Int)) (iterate (* choices) 1)), toPlace)
  where
    choices = toInteger columns * toInteger (rows - 1)
    toPlace number = (2 + fromInteger row, 1 + fromInteger column)
      where (row, column) = (number `mod` choices) `divMod` toInteger columns

-- | What has come from the terminal: the bytes since the last Escape, if they can still become a report, and the last
-- reports, the latest first.
data Received = Received B.ByteString [Place]

nothingReceived :: Received
nothingReceived = Received B.empty []

-- | Takes one more byte and keeps at most so many reports. Keys between the reports are passed over.
receive :: Int -> Received -> Word8 -> Received
receive keep (Received begun reports) byte
  | byte == 0x1b = Received (B.singleton byte) reports
  | B.null begun = Received begun reports
  | byte == 0x52, Just place <- report = Received B.empty (take keep (place : reports))
  | B.length begun > 16 = Received B.empty reports
  | otherwise = Received (B.snoc begun byte) reports
  where
    report = do
      (row, column) <- C.break (== ';') <$> B.stripPrefix (C.pack "\ESC[") begun
      (,) <$> number row <*> number (B.drop 1 column)
    number digits
      | not (B.null digits), C.all isDigit digits = fst <$> C.readInt digits
      | otherwise = Nothing

-- | Whether the last reports are exactly these, in this order.
acknowledges :: [Place] -> Received -> Bool
acknowledges places (Received _ reports) = not (null places) && reverse reports == places
#endif

-- | Writes a question and reads the key that answers it. Keys pressed before the question reached the terminal do not
-- count. Left says why none can.
getKeyAtQuestion :: IO () -> IO (Either String (Maybe Char))
#ifdef linux_HOST_OS
getKeyAtQuestion = getAcknowledgedKey
#else
getKeyAtQuestion write = write >> Right <$> getFreshKey
#endif

withNoBuffering :: IO a -> IO a
withNoBuffering action =
  bracket
    (hGetBuffering stdin)
    (hSetBuffering stdin)
    (\_ -> hSetBuffering stdin NoBuffering >> action)

-- | The viewport, if stdout is a terminal with an established window size.
terminalSize :: IO (Maybe (Int, Int))
#ifdef mingw32_HOST_OS
terminalSize = return Nothing
#else
terminalSize = alloca $ \width -> alloca $ \height -> do
  found <- c_terminalSize width height
  if found == 0 then return Nothing
    else Just <$> ((,) <$> (fromIntegral <$> peek width) <*> (fromIntegral <$> peek height))

foreign import ccall unsafe "repoconductor_terminal_size"
  c_terminalSize :: Ptr CInt -> Ptr CInt -> IO CInt
#endif

-- | What an interval with other terminal modes does before and after it.
data Modes attrs = Modes
  { current :: IO attrs
  , enter   :: attrs -> IO ()
  , leaving :: [(String, attrs -> IO ())]   -- ^ every one of these is tried, in this order
  , complain :: String -> IO ()             -- ^ for the failures of these when an exception is on its way
  }

-- | Runs an action and puts the terminal back. If that fails the action has still done what it did, so its result is
-- returned next to the reason. After such a reason nothing may be read from the terminal any more. An exception of
-- the action stays the one that is thrown.
keepingModes :: Modes attrs -> IO a -> IO (a, Maybe String)
keepingModes modes action = mask $ \restore -> do
  attrs <- current modes
  result <- try (restore (enter modes attrs >> action))
  failures <- concat <$> mapM (attempt attrs) (leaving modes)
  let trouble = if null failures then Nothing else Just (intercalate ", " failures)
  case result of
    Right value -> return (value, trouble)
    Left primary -> do
      forM_ trouble $ \why -> try (complain modes why) :: IO (Either IOException ())
      throwIO (primary :: SomeException)
  where
    attempt attrs (what, step) = either (failed what) (const []) <$> try (step attrs)
    failed :: String -> IOException -> [String]
    failed what problem = ["could not " ++ what ++ " (" ++ show problem ++ ")"]

-- | A busy dashboard has no prompt. Keep signal keys active and discard
-- queued input before restoring the original modes, also on interruption.
whileBusy :: IO a -> IO (a, Maybe String)
#ifdef mingw32_HOST_OS
whileBusy action = (\result -> (result, Nothing)) <$> action
#else
whileBusy = keepingModes Modes
  { current = getTerminalAttributes stdInput
  , enter = \attrs -> setTerminalAttributes stdInput (withoutMode attrs EnableEcho) Immediately
  , leaving = [ ("discard the keys typed in the meantime", const (discardData stdInput InputQueue))
              , ("restore the terminal", \attrs -> setTerminalAttributes stdInput attrs Immediately) ]
  , complain = onStderr }

onStderr :: String -> IO ()
onStderr why = hPutStrLn stderr ("RepoConductor " ++ why)
#endif

-- | An interactive child owns its terminal while it runs, but cannot leave its
-- modes behind for the next child or the dashboard.
withTerminalModes :: IO a -> IO (a, Maybe String)
#ifdef mingw32_HOST_OS
withTerminalModes action = (\result -> (result, Nothing)) <$> action
#else
withTerminalModes = keepingModes Modes
  { current = try (getTerminalAttributes stdInput) :: IO (Either IOException TerminalAttributes)
  , enter = const (return ())
  , leaving = [("restore the terminal", either (const (return ())) (\attrs -> setTerminalAttributes stdInput attrs Immediately))]
  , complain = onStderr }
#endif

getConfigPath :: String -> IO FilePath
#ifdef mingw32_HOST_OS
getConfigPath path = do
  localAppData <- getEnv "LOCALAPPDATA"
  return $ localAppData </> path 
#else
getConfigPath path = do
  homeDir <- getHomeDirectory
  return $ homeDir </> ".config" </> path 
#endif

-- | Whether something exists at a path. An error is not absence.
data Presence = Present | Absent | Unknown String
  deriving (Eq, Show)

-- | Looks at the path itself, not at what a symbolic link there points to.
pathPresence :: FilePath -> IO Presence
#ifdef mingw32_HOST_OS
pathPresence path = do
  exists <- doesPathExist path
  return (if exists then Present else Absent)
#else
pathPresence path = do
  result <- try (getSymbolicLinkStatus path)
  return $ case result of
    Right _ -> Present
    Left problem
      | (Errno <$> ioe_errno problem) `elem` [Just eNOENT, Just eNOTDIR] -> Absent
      | otherwise -> Unknown (show problem)
#endif

-- | Whether two paths name the same directory, through whatever links or spelling.
sameDirectory :: FilePath -> FilePath -> IO (Either String Bool)
#ifdef mingw32_HOST_OS
sameDirectory one other = Right <$> ((==) <$> canonicalizePath one <*> canonicalizePath other)
#else
sameDirectory one other = do
  result <- try ((,) <$> getFileStatus one <*> getFileStatus other)
  return $ case result of
    Left problem -> Left (show (problem :: IOException))
    Right (a, b) -> Right (deviceID a == deviceID b && fileID a == fileID b)
#endif
