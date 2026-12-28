{-# LANGUAGE OverloadedStrings #-}

-- | Resolve the administrative and common directories the same way when
-- checking launch scope and when collecting stronger job ownership evidence.
module GitDirectory (Pointer, Layout(..), directories, allowed) where

import Control.Exception (IOException, bracket, bracketOnError, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Exclusions as X
import FileNames (fileName)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files
import System.Posix.IO (closeFd, fdToHandle)
import System.IO (hClose)
import System.Posix.Types (DeviceID, FileID)
import Tags.Native (openInput, realPath)
import Tags.Store (entry)

-- Rewriting a gitfile in place can leave both its inode and common store
-- unchanged. Keep both its identity and its exact bytes.
data Pointer = Pointer DeviceID FileID ByteString deriving Eq

data Layout a = Layout (Maybe Pointer) FilePath a (Maybe Pointer) FilePath a

-- Scope alone does not require birth times. A lookup error must not
-- expose an address, an inherited setting or a Git pointer.
allowed :: X.Rules -> FilePath -> Maybe FilePath -> IO (Either ByteString ())
allowed rules cwd explicit
  | not (X.active rules) = return (Right ())
  | otherwise = do
      result <- try $ do
        X.requireDirectory rules cwd
        let check path = () <$ directories rules (X.requireDirectory rules) path
        case explicit of
          Just store -> check (cwd </> store)
          Nothing -> do
            let marker = cwd </> ".git"
            found <- entry marker
            maybe (return ()) (const (check marker)) found
      return (either (const (Left (C.pack X.refusal)) :: IOException -> Either ByteString ()) Right result)

directories :: X.Rules -> (FilePath -> IO a) -> FilePath -> IO (Layout a)
directories rules identify path = do
  X.requireFile rules X.FollowLink path
  location <- realPath path
  info <- getFileStatus location
  (pointer, directory) <- if isDirectory info then return (Nothing, location) else do
    (mark, bytes) <- readPointer rules location
    relative <- maybe (fail "invalid gitfile") decode (B.stripPrefix "gitdir: " bytes)
    destination <- realPath (takeDirectory path </> relative)
    return (Just mark, destination)
  X.requireFile rules X.FollowLink directory
  own <- identify directory
  let file = directory </> "commondir"
  X.requireFile rules X.FollowLink file
  present <- entry file
  case present of
    Nothing -> return (Layout pointer directory own Nothing directory own)
    Just _ -> do
      (mark, bytes) <- realPath file >>= readPointer rules
      name <- decode bytes
      shared <- realPath (directory </> name)
      X.requireFile rules X.FollowLink shared
      Layout pointer directory own (Just mark) shared <$> identify shared
  where
    decode raw = do
      let bytes = C.dropWhileEnd (`elem` ("\r\n" :: String)) raw
      when (B.null bytes || B.elem 0 bytes) (fail "empty or invalid Git directory")
      fileName bytes >>= maybe (fail "unrepresentable Git directory") return

readPointer :: X.Rules -> FilePath -> IO (Pointer, ByteString)
readPointer rules path = do
  X.requireFile rules X.FollowLink path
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
