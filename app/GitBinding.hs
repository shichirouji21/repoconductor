{-# LANGUAGE OverloadedStrings #-}

-- | The filesystem evidence available before even the first Git job can run.
-- A worktree has its own administrative directory, but may share its refs.
module GitBinding
  ( Binding, snapshot, gitDirectory, store, adminPath, commonPath
  , validate, validateFor, pathReply, inputs, Version, versionOf
  ) where

import Capture (MachineFormat(OpaqueFacts))
import Control.Exception (try)
import qualified Exclusions as X
import GitDirectory (Pointer, Layout(..), directories)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Measure (Own(..), Scope(..), lookingWith, ownRepository)
import Publish.Git (Git, exclusions, askingValidatedAs, fileName)
import Publish.Model (Trouble)
import System.FilePath ((</>))
import System.Posix.Files
import System.Posix.Types (DeviceID, FileID, FileMode)
import Foreign.C.Error (Errno(..), eNOENT, eNOTDIR)
import GHC.IO.Exception (IOException(ioe_errno))
import Tags.Format (Stamp)
import Tags.Native (fingerprint)

data Binding = Binding
  { top :: Maybe Stamp
  , _gitFile :: Maybe Pointer
  , adminPath :: FilePath
  , admin :: Stamp
  , _commonFile :: Maybe Pointer
  , commonPath :: FilePath
  , store :: Stamp
  } deriving Eq

snapshot :: X.Rules -> FilePath -> IO (Either Trouble Binding)
snapshot rules path = stable $ do
  X.require rules path
  owner <- fingerprint path
  found <- bindingAt rules (path </> ".git")
  return found { top = Just owner }

-- A local receiver can itself name an administrative directory or gitfile.
gitDirectory :: X.Rules -> FilePath -> IO (Either Trouble Binding)
gitDirectory rules = stable . bindingAt rules

stable :: IO Binding -> IO (Either Trouble Binding)
stable readOne = do
  result <- try $ do
    first <- readOne
    second <- readOne
    unless (first == second) (fail "changed")
    return first
  return $ either (const (Left "repository identity changed or could not be verified") :: IOException -> Either Trouble Binding) Right result

bindingAt :: X.Rules -> FilePath -> IO Binding
bindingAt rules path = do
  Layout pointer directory own link shared common <- directories rules fingerprint path
  return (Binding Nothing pointer directory own link shared common)

-- | What tells one state of a file from another without reading it. Git is
-- still the source of the facts. A device such as /dev/null has no contents
-- to change, only its times do.
data Version = Absent | Device DeviceID FileID DeviceID
             | Version DeviceID FileID FileMode Integer Rational Rational
  deriving Eq

-- A link is followed, as Git does. One without a target is a state too.
versionOf :: X.Rules -> FilePath -> IO Version
versionOf rules path = do
  X.requireFile rules X.FollowLink path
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
inputs :: X.Rules -> Binding -> IO (Either Trouble [Version])
inputs rules binding = do
  let own = adminPath binding
  result <- try $ mapM (versionOf rules) [own </> "HEAD", own </> "index", own </> "config.worktree", commonPath binding </> "config"]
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
  current <- ExceptT (snapshot (exclusions how) path)
  unless (current == binding) (throwError changed)
  where
    changed = "repository identity changed or Git found a different directory"
    check :: Stamp -> ByteString -> ExceptT Trouble IO ()
    check expected bytes = do
      when (B.null bytes || B.elem 0 bytes) (throwError changed)
      name <- liftIO (fileName bytes) >>= maybe (throwError changed) return
      ExceptT (fmap (either (Left . C.pack) Right) (X.permit (exclusions how) (path </> name)))
      answer <- liftIO (try (fingerprint (path </> name)) :: IO (Either IOException Stamp))
      unless (answer == Right expected) (throwError changed)
