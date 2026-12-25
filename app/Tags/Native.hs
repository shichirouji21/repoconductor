{-# LANGUAGE ForeignFunctionInterface #-}

-- | Strict name resolution, directory lifetime evidence and the descriptor
-- operations used by the tag store. The caller owns each returned descriptor.
module Tags.Native
  ( realPath, fingerprint, openDirectory, openInput, openPrivate
  , checkWritable, checkProtection, tryLock, unlock, syncFile
  ) where

import Control.Exception (bracket)
import Control.Monad (unless)
import qualified Data.ByteString as B
import Data.Word (Word64)
import Foreign.C.Error
  ( throwErrnoIfMinus1, throwErrnoIfMinus1_, throwErrnoPathIfMinus1
  , throwErrnoPathIfMinus1_, throwErrnoPathIfNull )
import Foreign.C.String (CString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import Publish.Git (asBytes, fileName)
import System.Posix.Types (Fd(..))
import Tags.Format (Stamp(..))

foreign import ccall safe "rc_real_path" resolve :: CString -> IO CString
foreign import ccall safe "rc_fingerprint" identify :: CString -> Ptr Word64 -> IO CInt
foreign import ccall safe "rc_open_directory" directory :: CString -> IO CInt
foreign import ccall safe "rc_open_input" input :: CString -> IO CInt
foreign import ccall safe "rc_open_private" private :: CString -> IO CInt
foreign import ccall safe "rc_check_writable" writable :: CString -> IO CInt
foreign import ccall safe "rc_check_protection" protection :: Fd -> IO CInt
foreign import ccall safe "rc_try_lock" acquire :: Fd -> IO CInt
foreign import ccall safe "rc_unlock" release :: Fd -> IO CInt
foreign import ccall safe "fsync" sync :: Fd -> IO CInt

-- The native FilePath can include GHC byte escapes, especially in the C locale.
withPath :: FilePath -> (CString -> IO a) -> IO a
withPath path use = do
  bytes <- asBytes path
  back <- fileName bytes
  unless (back == Just path && not (B.elem 0 bytes)) $
    ioError (userError "cannot pass this path exactly to the filesystem")
  B.useAsCString bytes use

realPath :: FilePath -> IO FilePath
realPath path = withPath path $ \p -> do
  bytes <- bracket (throwErrnoPathIfNull "resolve path" path (resolve p)) free B.packCString
  fileName bytes >>= maybe (ioError (userError "cannot decode the resolved path exactly")) pure

fingerprint :: FilePath -> IO Stamp
fingerprint path = withPath path $ \p -> allocaArray 4 $ \fields -> do
  throwErrnoPathIfMinus1_ "check directory identity and birth time" path (identify p fields)
  let field n = toInteger <$> peekElemOff fields n
  Stamp <$> field 0 <*> field 1 <*> field 2 <*> field 3

openDirectory, openInput, openPrivate :: FilePath -> IO Fd
openDirectory = open "open tag directory" directory
openInput = open "open tag file" input
openPrivate = open "create private tag file" private

open :: String -> (CString -> IO CInt) -> FilePath -> IO Fd
open purpose call path = withPath path $ \p ->
  Fd <$> throwErrnoPathIfMinus1 purpose path (call p)

checkWritable :: FilePath -> IO ()
checkWritable path = withPath path $ \p ->
  throwErrnoPathIfMinus1_ "check tag file write access" path (writable p)

checkProtection :: Fd -> IO ()
checkProtection fd = do
  result <- throwErrnoIfMinus1 "check tag file permissions and ACLs" (protection fd)
  unless (result == 0) $ ioError (userError "unsupported ACL or file protection on tag file or directory")

-- Only contention is a reason to wait. Never turn a lock error into a timeout.
tryLock :: Fd -> IO Bool
tryLock fd = (== 1) <$> throwErrnoIfMinus1 "lock tag directory" (acquire fd)

unlock, syncFile :: Fd -> IO ()
unlock fd = throwErrnoIfMinus1_ "unlock tag directory" (release fd)
syncFile fd = throwErrnoIfMinus1_ "sync tag file" (sync fd)
