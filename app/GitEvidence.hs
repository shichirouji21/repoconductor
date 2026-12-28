{-# LANGUAGE OverloadedStrings #-}

-- | The local files behind the facts that allow a job to write.
--
-- Git can answer from a file that changes before the answer arrives, and then reads the new one when it acts. So the
-- versions of these files are taken before Git is asked, and compared without another Git call when everything has
-- been answered. A new question never renews them. Only what the job itself has just written is looked at again.
--
-- A change after the last comparison is not seen, nor one that is undone between two of them.
module GitEvidence (Evidence, Part(..), gather, holds, wrote, elsewhere) where

import Control.Exception (IOException, try)
import Control.Monad (forM, unless)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import Capture (MachineFormat(OpaqueFacts))
import GitBinding (Binding, Version, adminPath, commonPath, pathReply, versionOf)
import Publish.Git (Git, exclusions, watchScope, askingConfigValidated, environmentOf, fileMarkers, fileName, git, inByteLocale, machineResponse, referenceMarkers, silentReply, withVariable)
import Publish.Model (Ref, Trouble)
import System.Posix.Files (FileStatus, fileSize, getFileStatus, isRegularFile)

data Part = Settings | Checkout | Index | References deriving (Eq, Ord, Show, Enum, Bounded)

type Facts = [(FilePath, Version)]

data Evidence = Evidence (Part -> IO Facts) (Map.Map Part Facts)

type Check = ExceptT Trouble IO

-- | Names the files, takes their versions, and names them once more: a setting can bring in further files.
gather :: Git -> FilePath -> Binding -> [Ref] -> IO (Either Trouble Evidence)
gather how directory binding references = runExceptT $ do
  bytewise <- liftIO (inByteLocale how)
  names <- mapM exact references
  system <- systemSettings bytewise
  let configured = (\(files, _) -> sort (nub (system ++ files ++ personal))) <$> settings how directory bytewise
  before <- configured
  let look part = case part of
        Settings -> versions (before ++ [own </> "config.worktree", common </> "config"])
        Checkout -> versions (map (own </>) ("HEAD" : markers))
        Index -> versions [own </> "index"]
        References -> (++) <$> versions (nub [common </> "packed-refs", common </> tables, own </> tables])
                           <*> (concat <$> mapM (reference (5 :: Int) . (common </>)) names)
  seen <- readable (Map.fromList <$> mapM (\part -> (,) part <$> look part) [minBound ..])
  after <- configured
  unless (before == after) (throwError (changed Settings))
  let evidence = Evidence look seen
  ExceptT (holds [minBound ..] evidence)
  return evidence
  where
    own = adminPath binding
    common = commonPath binding
    tables = "reftable" </> "tables.list"
    markers = map (C.unpack . fst) (referenceMarkers ++ fileMarkers)
    versions = mapM (\path -> (,) path <$> versionOf (exclusions how) path)

    -- A branch can be a symbolic reference. Its own file then stays as it is when the branch moves.
    reference depth path = do
      version <- versionOf (exclusions how) path
      next <- symbolic path
      rest <- case next of
        Just name | depth > 0 -> reference (depth - 1) (common </> name)
                  | otherwise -> fail "too many symbolic references"
        Nothing -> return []
      return ((path, version) : rest)
    symbolic path = do
      found <- try (getFileStatus path) :: IO (Either IOException FileStatus)
      case found of
        Right status | isRegularFile status && fileSize status <= 4096 -> do
          text <- B.readFile path
          case B.stripPrefix "ref: " text of
            Just name -> fileName (C.takeWhile (/= '\n') name) >>= maybe (fail "unusable reference") (return . Just)
            Nothing -> return Nothing
        _ -> return Nothing

    -- Git does not name a file of the user or the system that is missing or empty.
    personal = case (environmentOf how "GIT_CONFIG_GLOBAL", environmentOf how "XDG_CONFIG_HOME") of
      (Just file, _) -> [directory </> file | not (null file)]
      (Nothing, Just place) | not (null place) -> (place </> "git" </> "config") : atHome [".gitconfig"]
      _ -> atHome [".gitconfig", ".config" </> "git" </> "config"]
    atHome files = [home </> file | Just home <- [environmentOf how "HOME"], file <- files]

    -- Git names this file even if it is missing or empty. Only two other answers have a meaning: silence with status
    -- 1 when such a file is switched off, and status 129 from a Git that does not know the question yet. That one
    -- hands the name to an editor. Anything else is no answer, and says nothing about the file.
    systemSettings bytewise = do
      result <- liftIO (git bytewise directory ["var", "GIT_CONFIG_SYSTEM"])
      case machineResponse result of
        Right (ExitSuccess, reply) -> named reply
        Right (ExitFailure 1, _) | silentReply result, Just _ <- environmentOf how "GIT_CONFIG_NOSYSTEM" -> return []
        Right (ExitFailure 129, reply) | B.null reply -> do
          older <- liftIO (git (withVariable "GIT_EDITOR" "printf '%s\\n'" bytewise) directory ["config", "--system", "--edit"])
          case machineResponse older of
            Right (ExitSuccess, path) -> named path
            _ -> unknown
        _ -> unknown
      where
        named = either (const unknown) (fmap (\path -> [directory </> path]) . exact) . pathReply
        unknown = throwError "Cannot tell where Git reads its system-wide settings from"

-- | The settings that are effective in a repository which Git reaches on its own, without being started there, and a
-- comparison of their files that runs no Git. The files of the user and the system belong to the job's own evidence.
--
-- The inner refusal says that Git could not read the settings. Whether that matters depends on whether it goes there.
-- Anything else that is wrong, such as a change, is the outer one.
elsewhere :: Git -> FilePath -> Binding -> IO (Either Trouble (Either Trouble ([(ByteString, Maybe ByteString)], IO (Either Trouble ()))))
elsewhere how directory binding = runExceptT $ do
  bytewise <- withVariable "GIT_DIR" (adminPath binding) <$> liftIO (inByteLocale how)
  let own = [commonPath binding </> "config", adminPath binding </> "config.worktree", adminPath binding </> "HEAD"]
      look files = readable (mapM (\path -> (,) path <$> versionOf (exclusions how) path) (nub (own ++ files)))
      ask = ExceptT (watchScope bytewise (runExceptT . settings how directory))
  -- Also if they cannot be read, the files must be the same after the question.
  alone <- look []
  first' <- ask
  case first' of
    Left why -> do
      again <- look []
      unless (alone == again) (throwError (changed Settings))
      return (Left why)
    Right before@(files, values) -> do
      let compared seen = look files >>= \now -> unless (seen == now) (throwError (changed Settings))
      seen <- look files
      after <- ask
      unless (Right before == after) (throwError (changed Settings))
      compared seen
      -- Where Git finds no repository it answers from the other files alone, and says nothing about it.
      mine <- readable (versionOf (exclusions how) (commonPath binding </> "config"))
      read' <- readable (mapM (versionOf (exclusions how)) files)
      unless (mine `elem` read') (throwError "Cannot verify the settings of a submodule")
      return (Right (values, runExceptT (compared seen)))

-- Every file that Git has read settings from, and every one that it would include. Those that do not exist yet belong to
-- them, and so do the ones whose condition does not hold now. The values are for decisions only.
settings :: Git -> FilePath -> Git -> Check ([FilePath], [(ByteString, Maybe ByteString)])
settings how directory bytewise = do
  records <- ExceptT (withheld <$> askingConfigValidated OpaqueFacts bytewise directory
    ["--list", "--show-origin", "--null"] [] originRecords)
  files <- forM records $ \(origin, key, value) -> do
    file <- traverse (fmap (directory </>) . exact) origin
    included <- if includes key then maybe (return []) (target file) value else return []
    return (maybe id (:) file included)
  return (sort (nub (concat files)), [(key, value) | (_, key, value) <- records])
  where
    includes key = key == "include.path" || ("includeif." `B.isPrefixOf` key && ".path" `B.isSuffixOf` key)

    target file value = concat <$> mapM expanded (nub [value, maybe value id (B.stripPrefix ":(optional)" value)])
      where
        expanded path
          | B.null path = return []
          | Just rest <- B.stripPrefix "~/" path, Just home <- environmentOf how "HOME" = (\name -> [home </> name]) <$> exact rest
          | "~" `B.isPrefixOf` path || "%(prefix)/" `B.isPrefixOf` path = do
              answer <- ExceptT (withheld <$> askingConfigValidated OpaqueFacts bytewise directory
                -- Read from no file, so that only the default can be the answer.
                ["--file", "/dev/null", "--type=path", "--default", path, "--get", "repoconductor.path"] "" Right)
              (: []) <$> (either throwError exact (pathReply answer))
          | otherwise = (\name -> [maybe directory takeDirectory file </> name]) <$> exact path

withheld :: Either Trouble a -> Either Trouble a
withheld = either (const (Left "Cannot verify the files with Git's settings")) Right

exact :: ByteString -> Check FilePath
exact bytes = liftIO (fileName bytes) >>= maybe (throwError "Cannot use a local Git path exactly in this locale") return

-- | Where each setting comes from, its name and its value. None of it may be shown.
originRecords :: ByteString -> Either Trouble [(Maybe ByteString, ByteString, Maybe ByteString)]
originRecords reply
  | B.null reply = Right []
  | Just body <- B.stripSuffix "\0" reply = pairs (B.split 0 body)
  | otherwise = invalid
  where
    invalid = Left "Git returned invalid setting origins"
    pairs [] = Right []
    pairs (origin : setting : rest) = do
      file <- case B.stripPrefix "file:" origin of
        Just path | not (B.null path) -> Right (Just path)
        _ | origin == "command line:" -> Right Nothing
          | otherwise -> invalid
      let (key, value) = C.break (== '\n') setting
      unless (C.elem '.' key) invalid
      -- Git writes the outer parts of a name in lower case. The name of a submodule in between keeps its own.
      ((file, key, if B.null value then Nothing else Just (B.drop 1 value)) :) <$> pairs rest
    pairs _ = invalid

-- | Whether these parts are still as they were. No Git runs here.
holds :: [Part] -> Evidence -> IO (Either Trouble ())
holds parts (Evidence look seen) = runExceptT $ mapM_ compared parts
  where
    compared part = do
      now <- readable (look part)
      unless (Map.lookup part seen == Just now) (throwError (changed part))

-- | After an own write to these parts. Everything else must have stayed the same.
wrote :: [Part] -> Evidence -> IO (Either Trouble Evidence)
wrote parts evidence@(Evidence look seen) = runExceptT $ do
  fresh <- readable (Map.fromList <$> mapM (\part -> (,) part <$> look part) parts)
  ExceptT (holds (filter (`notElem` parts) [minBound ..]) evidence)
  return (Evidence look (Map.union fresh seen))

changed :: Part -> Trouble
changed part = case part of
  Settings -> "Git settings changed during the check"
  Checkout -> "The checked out branch or an operation in progress changed during the check"
  Index -> "The Git index changed during the check"
  References -> "The branch or its upstream changed during the check"

readable :: IO a -> Check a
readable action = do
  result <- liftIO (try action)
  either (const (throwError "Could not verify local Git files") :: IOException -> Check a) return result
