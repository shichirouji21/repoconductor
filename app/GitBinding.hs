{-# LANGUAGE OverloadedStrings #-}

-- | The filesystem evidence available before even the first Git job can run.
-- A worktree has its own administrative directory, but may share its refs.
module GitBinding
  ( Binding, snapshot, gitDirectory, store, adminPath, commonPath
  , validate, validateFor, pathReply, inputs, Version, versionOf
  ) where

import Capture (MachineFormat(OpaqueFacts))
import Control.Exception (bracket, bracketOnError, try)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Measure (Own(..), Scope(..), lookingWith, ownRepository)
import Publish.Git (Git, askingValidatedAs, fileName)
import Publish.Model (Trouble)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files
import System.Posix.IO (closeFd, fdToHandle)
import System.IO (hClose)
import System.Posix.Types (DeviceID, FileID, FileMode)
import Foreign.C.Error (Errno(..), eNOENT, eNOTDIR)
import GHC.IO.Exception (IOException(ioe_errno))
import Tags.Format (Stamp)
import Tags.Native (fingerprint, openInput, realPath)
import Tags.Store (entry)

data Binding = Binding
  { top :: Maybe Stamp
  , _gitFile :: Maybe Pointer
  , adminPath :: FilePath
  , admin :: Stamp
  , _commonFile :: Maybe Pointer
  , commonPath :: FilePath
  , store :: Stamp
  } deriving Eq

-- Rewriting a gitfile in place can leave both its inode and common store
-- unchanged. Keep both its identity and its exact bytes.
data Pointer = Pointer DeviceID FileID ByteString deriving Eq

snapshot :: FilePath -> IO (Either Trouble Binding)
snapshot path = stable $ do
  owner <- fingerprint path
  found <- directories (path </> ".git")
  return found { top = Just owner }

-- A local receiver can itself name an administrative directory or gitfile.
gitDirectory :: FilePath -> IO (Either Trouble Binding)
gitDirectory = stable . directories

stable :: IO Binding -> IO (Either Trouble Binding)
stable readOne = do
  result <- try $ do
    first <- readOne
    second <- readOne
    unless (first == second) (fail "changed")
    return first
  return $ either (const (Left "repository identity changed or could not be verified") :: IOException -> Either Trouble Binding) Right result

directories :: FilePath -> IO Binding
directories path = do
  location <- realPath path
  info <- getFileStatus location
  (pointer, directory) <- if isDirectory info then return (Nothing, location) else do
    (mark, bytes) <- readPointer location
    relative <- maybe (fail "invalid gitfile") decode (B.stripPrefix "gitdir: " bytes)
    destination <- realPath (takeDirectory path </> relative)
    return (Just mark, destination)
  own <- fingerprint directory
  let file = directory </> "commondir"
  present <- entry file
  case present of
    Nothing -> return (Binding Nothing pointer directory own Nothing directory own)
    Just _ -> do
      (mark, bytes) <- realPath file >>= readPointer
      name <- decode bytes
      shared <- realPath (directory </> name)
      Binding Nothing pointer directory own (Just mark) shared <$> fingerprint shared
  where
    decode raw = do
      let bytes = C.dropWhileEnd (`elem` ("\r\n" :: String)) raw
      when (B.null bytes || B.elem 0 bytes) (fail "empty or invalid Git directory")
      fileName bytes >>= maybe (fail "unrepresentable Git directory") return

readPointer :: FilePath -> IO (Pointer, ByteString)
readPointer path = do
  before <- getFileStatus path
  unless (isRegularFile before) (fail "not a regular Git pointer")
  let acquire = bracketOnError (openInput path) closeFd $ \fd -> do
          actual <- getFdStatus fd
          unless (isRegularFile actual && deviceID actual == deviceID before && fileID actual == fileID before
                  && fileSize actual > 0 && fileSize actual <= 1024 * 1024) (fail "invalid Git pointer")
          handle <- fdToHandle fd
          return (actual,handle)
  bracket acquire (hClose . snd) $ \(actual,handle) -> do
    let size = fromIntegral (fileSize actual)
    bytes <- B.hGet handle (size + 1)
    unless (B.length bytes == size) (fail "changed Git pointer")
    return (Pointer (deviceID actual) (fileID actual) bytes, bytes)

-- | What tells one state of a file from another without reading it. Git is
-- still the source of the facts. A device such as /dev/null has no contents
-- to change, only its times do.
data Version = Absent | Device DeviceID FileID DeviceID
             | Version DeviceID FileID FileMode Integer Rational Rational
  deriving Eq

-- A link is followed, as Git does. One without a target is a state too.
versionOf :: FilePath -> IO Version
versionOf path = do
  itself <- existing (getSymbolicLinkStatus path)
  case itself of
    Nothing -> return Absent
    Just link | not (isSymbolicLink link) -> return (state link)
              | otherwise -> maybe (state link) state <$> existing (getFileStatus path)
  where
    existing look = do
      found <- try look
      case found of
        Right status -> return (Just status)
        Left err | (Errno <$> ioe_errno err) `elem` [Just eNOENT, Just eNOTDIR] -> return Nothing
                 | otherwise -> ioError err
    state status
      | isCharacterDevice status = Device (deviceID status) (fileID status) (specialDeviceID status)
      | otherwise = Version (deviceID status) (fileID status) (fileMode status) (toInteger (fileSize status))
                      (toRational (modificationTimeHiRes status)) (toRational (statusChangeTimeHiRes status))

-- | The files involved in one slow look at a repository.
inputs :: Binding -> IO (Either Trouble [Version])
inputs binding = do
  let own = adminPath binding
  result <- try $ mapM versionOf [own </> "HEAD", own </> "index", own </> "config.worktree", commonPath binding </> "config"]
  return (either failure Right result)
  where
    failure :: IOException -> Either Trouble [Version]
    failure _ = Left "Could not verify local Git files"

-- The answer is a single path, not a list of lines. Git appends one LF.
pathReply :: ByteString -> Either Trouble ByteString
pathReply raw = case B.stripSuffix "\n" raw of
  Just path | not (B.null path || B.elem 0 path) -> Right path
  _ -> Left "Git returned an incomplete or invalid directory"

validate :: Git -> FilePath -> Binding -> IO (Either Trouble ())
validate = validateFor OwnRepository

-- The filesystem evidence alone never authorizes a job. Ask Git using the
-- same discovery and owner checks as the command which will do the work.
validateFor :: Scope -> Git -> FilePath -> Binding -> IO (Either Trouble ())
validateFor scope how path binding = runExceptT $ do
  looking <- liftIO (lookingWith how)
  Own place _ <- ExceptT (ownRepository looking path scope)
  check (admin binding) place
  common <- ExceptT $ askingValidatedAs OpaqueFacts how path ["rev-parse","--git-common-dir"] pathReply
  check (store binding) common
  current <- ExceptT (snapshot path)
  unless (current == binding) (throwError changed)
  where
    changed = "repository identity changed or Git found a different directory"
    check :: Stamp -> ByteString -> ExceptT Trouble IO ()
    check expected bytes = do
      when (B.null bytes || B.elem 0 bytes) (throwError changed)
      name <- liftIO (fileName bytes) >>= maybe (throwError changed) return
      answer <- liftIO (try (fingerprint (path </> name)) :: IO (Either IOException Stamp))
      unless (answer == Right expected) (throwError changed)
