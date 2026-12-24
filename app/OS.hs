{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module OS
  ( getSingleChar, getFreshKey, getConfigPath, terminalSize, withTerminalModes
  , Presence(..), pathPresence, sameDirectory
  ) where

import Control.Exception (IOException, bracket, try)
import System.FilePath ((</>))
import System.IO (BufferMode(NoBuffering), hFlush, hGetBuffering, hSetBuffering, stdin, stdout)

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
import Data.Word (Word8)
import Foreign.C.Error (eNOENT, eNOTDIR, Errno(..))
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (Ptr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Storable (peek)
import GHC.IO.Exception (IOException(ioe_errno))
import System.Directory (getHomeDirectory)
import System.IO (hGetBufNonBlocking)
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
  where
    emptyInputBuffer = do
      count <- allocaBytes 4096 (\buffer -> hGetBufNonBlocking stdin buffer 4096)
      if count > 0 then emptyInputBuffer else return ()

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

-- | An interactive child owns its terminal while it runs, but cannot leave its
-- modes behind for the next child or the dashboard.
withTerminalModes :: IO a -> IO a
#ifdef mingw32_HOST_OS
withTerminalModes = id
#else
withTerminalModes action =
  bracket (try (getTerminalAttributes stdInput) :: IO (Either IOException TerminalAttributes))
    (either (const (return ())) (\attrs -> setTerminalAttributes stdInput attrs Immediately))
    (const action)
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
