-- | The live name changes at exactly one rename. Only the editor holds the
-- parent lock. A reader keeps its own open file across a replacement.
module Tags.Store
  ( entry, ConfigFile, configFile, checkStore, readStore, readExactly
  , transact, transactWith, CopyOps(..), Change(..), Stage(..), Result(..) ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, bracket_, catch, finally, mask, mask_, try)
import Control.Monad (unless, when)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (intercalate)
import Foreign.C.Error (Errno(..), eNOENT)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (castPtr, plusPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOException(ioe_errno))
import System.Directory (removeDirectory)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (SeekMode(AbsoluteSeek))
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Directory (createDirectory)
import System.Posix.Files
import System.Posix.IO (closeFd, fdReadBuf, fdSeek, fdWriteBuf)
import System.Posix.Temp (mkdtemp)
import System.Posix.Types (DeviceID, Fd, FileID, FileMode, FileOffset)
import System.Posix.User (getEffectiveUserID)
import Tags.Native

data Change = Change { output :: ByteString, backup :: Bool, recheck :: IO () }

-- | A warning after replacement must never be reported as a failed edit.
data Result = Saved [String] | Unchanged | NotSaved String deriving (Eq, Show)

-- | Observations at the boundary, including the first actual lock conflict.
data Stage = Waiting | Locked | ReadInput | Created FilePath | Partial FilePath
           | Syncing FilePath | Closed FilePath | BackupReady | Staged | Published
           | Cleaning FilePath
  deriving (Eq, Show)

attempt :: IO a -> IO (Either IOException a)
attempt = try

-- Only a missing component counts. In particular, ENOTDIR and a broken
-- symlink are errors even if they occur above the store itself.
entry :: FilePath -> IO (Maybe FileStatus)
entry p = do
  result <- attempt (getSymbolicLinkStatus p)
  case result of
    Left e | (Errno <$> ioe_errno e) == Just eNOENT -> return Nothing
           | otherwise -> ioError e
    Right s -> return (Just s)

parentExists :: Bool -> FilePath -> IO Bool
parentExists create dir = do
  found <- entry dir
  case found of
    Just _ -> directory
    Nothing -> do
      let parent = takeDirectory dir
      when (parent == dir) (fail "cannot find tags parent")
      _ <- parentExists create parent
      if not create then return False else do
        createDirectory dir 0o700 `catch` \e -> unless (isAlreadyExistsError e) (ioError e)
        directory
  where
    directory = do
      status <- getFileStatus dir
      unless (isDirectory status) (fail ("not a directory: " ++ dir))
      return True

destination :: FilePath -> IO FilePath
destination p = do
  found <- entry p
  case found of
    Nothing -> (</> takeFileName p) <$> realPath (takeDirectory p)
    Just s | isSymbolicLink s || isRegularFile s -> realPath p
           | otherwise -> fail ("expected a regular tags file: " ++ p)

-- Keep only the resolved name and identity verified at startup. The
-- settings themselves stay fixed, even if a link is redirected later.
data ConfigFile = ConfigFile !FilePath !DeviceID !FileID

configFile :: FilePath -> FileStatus -> ConfigFile
configFile path s = ConfigFile path (deviceID s) (fileID s)

-- Protect both the file we loaded and the one a restart would use.
-- The open source may no longer be under its old name. Compare it too.
separate :: Maybe ConfigFile -> FilePath -> FilePath -> Maybe FileStatus -> IO ()
separate startup path target source = do
  let config = takeDirectory path </> "config.toml"
      live = do
        present <- entry config
        case present of
          Nothing -> return Nothing
          Just _ -> do
            status <- getFileStatus config
            unless (isRegularFile status) refused
            resolved <- realPath config
            return (Just (configFile resolved status))
      refused = fail "Cannot keep tags.shi separate from config.toml. Check both files and links, then restart"
  current <- attempt live >>= either (const refused) return
  actual <- destination path
  unless (actual == target) (fail "tag destination changed while editing")
  present <- entry target
  let overlaps (ConfigFile name device number) =
        name == target || any (\s -> deviceID s == device && fileID s == number) [s | Just s <- [present,source]]
  when (any overlaps [file | Just file <- [startup,current]]) refused

checkStore :: Maybe ConfigFile -> FilePath -> IO ()
checkStore startup path = do
  target <- destination path
  separate startup path target Nothing

readStore :: Maybe ConfigFile -> FilePath -> IO (Maybe ByteString)
readStore startup path = do
  present <- parentExists False (takeDirectory path)
  if not present then return Nothing else do
    target <- destination path
    let check = separate startup path target
    check Nothing
    original <- readRegular (check . Just) False target
    check (fst <$> original)
    return (snd <$> original)

readRegular :: (FileStatus -> IO ()) -> Bool -> FilePath -> IO (Maybe (FileStatus, ByteString))
readRegular check writing path = do
  exists <- entry path
  case exists of
    Nothing -> return Nothing
    Just info -> do
      regular info
      bracket (openInput path) closeFd $ \fd -> do
        s <- getFdStatus fd
        regular s
        check s
        when writing $ do
          uid <- getEffectiveUserID
          unless (fileOwner s == uid && linkCount s == 1) $
            fail "tags must be owned by you and have no hard links"
          when (fileMode s .&. 0o7000 /= 0) $ fail "special tag file permissions"
          when (fileMode s .&. 0o200 == 0) $ fail "tags are read-only"
          checkProtection fd
          checkWritable path
        contents <- readExactly fd (fileSize s)
        return (Just (s,contents))
  where
    regular s = unless (isRegularFile s) (fail ("not a regular file: " ++ path))

-- No lazy handle can escape the protected read. Use unbuffered descriptors
-- throughout, including partial transfers. Zero from write is not progress.
readExactly :: Fd -> FileOffset -> IO ByteString
readExactly fd expected = allocaBytes size $ \buf -> do
  when (expected < 0 || toInteger expected > toInteger (maxBound :: Int)) $
    fail "tags file is too large to represent"
  let readChunk n = do
        count <- fdReadBuf fd buf (fromIntegral n)
        B.packCStringLen (castPtr buf, fromIntegral count)
      loop left previousLF chunks
        | left == 0 = do
            end <- readChunk (1 :: Int)
            unless (B.null end) (fail "extra data in tags file")
            return $! B.concat (reverse chunks)
        | otherwise = do
            chunk <- readChunk (min size left)
            when (B.null chunk) (fail "short read of tags file")
            when ((previousLF && B.head chunk == 10) || B.pack [10,10] `B.isInfixOf` chunk) $
              fail "empty line in tags file"
            loop (left - B.length chunk) (B.last chunk == 10) (chunk:chunks)
  when (expected > 0) $ do
    _ <- fdSeek fd AbsoluteSeek (expected - 1)
    final <- readChunk (1 :: Int)
    unless (final == B.singleton 10) $ fail "incomplete tags file (missing final LF)"
    _ <- fdSeek fd AbsoluteSeek 0
    return ()
  loop (fromIntegral expected) True []
  where size = 65536

writeAll :: Fd -> ByteString -> IO ()
writeAll fd bytes = B.useAsCStringLen bytes $ \(buf,len) ->
  let go n | n == len = return ()
           | otherwise = do
               wrote <- fdWriteBuf fd (castPtr buf `plusPtr` n) (fromIntegral (len - n))
               when (wrote == 0) (fail "incomplete tag write")
               go (n + fromIntegral wrote)
  in go 0

acquire :: (Stage -> IO ()) -> Fd -> IO ()
acquire tell fd = do
  start <- getMonotonicTimeNSec
  let loop first = do
        now <- getMonotonicTimeNSec
        when (now - start >= 3000000000) $
          fail "another editor holds the tag directory lock. Wait for it to finish and try again"
        held <- tryLock fd
        unless held $ do
          when first (tell Waiting)
          threadDelay 20000
          loop False
  loop True

-- | The operations that can report a late write error. Close consumes the
-- descriptor even on failure. Production callers always use 'transact'.
data CopyOps = CopyOps
  { syncCopy :: FilePath -> Fd -> IO ()
  , closeCopy :: FilePath -> Fd -> IO ()
  }

transact :: Maybe ConfigFile -> (Stage -> IO ()) -> FilePath -> (Maybe ByteString -> IO (Maybe Change)) -> IO Result
transact = transactWith (CopyOps (const syncFile) (const closeFd))

transactWith :: CopyOps -> Maybe ConfigFile -> (Stage -> IO ()) -> FilePath -> (Maybe ByteString -> IO (Maybe Change)) -> IO Result
transactWith ops startup tell path decide = mask $ \restore -> do
  committed <- newIORef False
  problems <- newIORef []
  let note e = modifyIORef' problems (show (e :: IOException) :)
      cleanup action = action `catch` note
      locked target fd = do
        tell Locked
        let check = separate startup path target
        check Nothing
        original <- readRegular (check . Just) True target
        let verify = check (fst <$> original)
        tell ReadInput
        verify
        proposed <- decide (snd <$> original)
        verify
        case proposed of
          Nothing -> return ()
          Just change -> do
            checkProtection fd
            let parent = takeDirectory target
                prefix = parent </> ".tags-"
                discard dir = do
                  cleanup (tell (Cleaning dir)) `finally` cleanup (removeDirectory dir)
            bracket (mkdtemp prefix) discard $ \dir -> do
              bracket (openDirectory dir) closeFd $ \stage -> do
                status <- getFdStatus stage
                owned 0o700 status
                checkProtection stage
              case original of
                Just (_,raw) | backup change -> do
                  verify
                  withCopy ops cleanup tell (return False) dir "original" raw Nothing $ \temp -> do
                    let name = parent </> ("tags.shi.backup-" ++ takeFileName dir)
                    verify
                    createLink temp name
                    tell BackupReady
                    verify
                _ -> return ()
              withCopy ops cleanup tell (readIORef committed) dir "candidate" (output change) (fst <$> original) $ \temp -> do
                tell Staged
                verify
                recheck change
                mask_ $ do
                  verify
                  rename temp target
                  writeIORef committed True
                tell Published
      run = do
        _ <- parentExists True (takeDirectory path)
        target <- destination path
        separate startup path target Nothing
        bracket (openDirectory (takeDirectory target)) (cleanup . closeFd) $ \fd ->
          bracket_ (acquire tell fd) (cleanup (unlock fd)) (locked target fd)
  outcome <- attempt (restore run)
  done <- readIORef committed
  errors <- reverse <$> readIORef problems
  let issues = either (\e -> show e : errors) (const errors) outcome
  return $ if done then Saved issues else
    if null issues then Unchanged else NotSaved (intercalate ". " issues)

owned :: FileMode -> FileStatus -> IO ()
owned mode s = do
  uid <- getEffectiveUserID
  unless (fileOwner s == uid && fileMode s .&. 0o7777 == mode) $
    fail "could not protect temporary tags"

-- Every payload is inside a fresh, checked 0700 directory even when the
-- final mode is less restrictive. A failed exclusive create owns no name.
withCopy :: CopyOps -> (IO () -> IO ()) -> (Stage -> IO ()) -> IO Bool -> FilePath -> FilePath
         -> ByteString -> Maybe FileStatus -> (FilePath -> IO ()) -> IO ()
withCopy ops cleanup tell published dir name bytes metadata use = mask $ \restore -> do
  let path = dir </> name
      remove = do
        moved <- published
        unless moved (removeLink path)
      fill fd = do
        owned 0o600 =<< getFdStatus fd
        checkProtection fd
        tell (Created path)
        let (first,rest) = B.splitAt (B.length bytes `div` 2) bytes
        writeAll fd first
        tell (Partial path)
        writeAll fd rest
        case metadata of
          Nothing -> return ()
          Just old -> do
            let mode = fileMode old .&. 0o777
            status <- getFdStatus fd
            when (fileGroup status /= fileGroup old) $
              setFdOwnerAndGroup fd (fileOwner old) (fileGroup old)
            setFdMode fd mode
            actual <- getFdStatus fd
            owned mode actual
            unless (fileGroup actual == fileGroup old) $ fail "tag group would change"
            checkProtection fd
        tell (Syncing path)
        syncCopy ops name fd
  fd <- openPrivate path
  (do restore (fill fd) `finally` closeCopy ops name fd
      restore $ do
        tell (Closed path)
        verified <- readRegular (const (return ())) False path
        unless ((snd <$> verified) == Just bytes) (fail "tag copy verification failed")
        use path) `finally` cleanup remove
