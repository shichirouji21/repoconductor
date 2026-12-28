{-# LANGUAGE OverloadedStrings #-}

-- | One look at a repository for the dashboard, and the check that Git works on the directory that was selected.
--
-- A look runs two Git commands. Where they leave something open there are more: one asks whether a branch without an
-- upstream in the status has one configured, and up to three what a HEAD in parentheses is, whether it has an exact tag
-- and which. With references outside of files there are two more for the operations.
module Measure (Looking, lookingWith, measure, Scope(..), Own(..), ownRepository, troubleReport) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (nub)
import qualified Exclusions as X
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (IOMode(ReadMode), withBinaryFile)
import Capture
import Dashboard
import OS (sameDirectory)
import Publish.Git
import Publish.Model (InProgress(..), Operation(..), Trouble)
import Publish.Parse
import Publish.Text (Charset, showText)
import Reading

-- | Git for looking, and the same for the one question with a pattern. Made once, before the work is spread.
data Looking = Looking Git Git

lookingWith :: Git -> IO Looking
lookingWith acquired = do
  how <- forObservation acquired
  Looking how <$> inByteLocale how

-- | What a command needs to be the selected directory's own: its repository, or its working tree as well.
data Scope = OwnRepository | OwnWorktree
  deriving (Eq, Show)

-- | Where Git keeps the state of this very working tree, and whether its references are files.
data Own = Own ByteString Bool

troubleReport :: Charset -> String -> Trouble -> Report
troubleReport charset label trouble = Report label Failed text [] (map operationCause text) [] []
  where text = showText charset trouble

-- | Lets Git find the repository as it does for any command, its checks of the owner included, and then compares what it
-- found with the directory. Git goes on to the directories above when a @.git@ directory is no repository, and a
-- setting can name another working tree.
ownRepository :: Looking -> FilePath -> Scope -> IO (Either Trouble Own)
ownRepository (Looking how _) directory scope = do
  answer <- askingValidatedAs OpaqueFacts how directory ("rev-parse" : questions) found
  case answer of
    Left trouble -> return (Left trouble)
    Right (Left other) -> return (Left other)
    Right (Right (place, files)) -> fileName place >>= \name -> case name of
      Nothing -> return (Left "the location of the Git directory cannot be handled exactly in this locale")
      Just path -> fmap (const (Own place files)) <$> belongs path
  where
    questions = case scope of
      OwnRepository -> ["--absolute-git-dir"]
      OwnWorktree   -> ["--show-ref-format", "--is-inside-work-tree", "--show-cdup", "--absolute-git-dir"]
    -- The path comes last and may contain line breaks. A Git that does not know the question about the format repeats
    -- it, and can only read references in files. An answer that names something else is a good answer, too.
    found text = case scope of
      OwnRepository -> Right . flip (,) True <$> pathIn text
      OwnWorktree -> case C.break (== '\n') text of
        (format, rest)
          | not (validFormat format) -> Left "Git did not describe the repository as expected"
          | "\ntrue\n\n" `B.isPrefixOf` rest -> Right . flip (,) (format /= "reftable") <$> pathIn (B.drop 7 rest)
          | "\ntrue\n" `B.isPrefixOf` rest -> Right (Left "Not a repository of its own: Git finds one in a directory above")
          | "\nfalse\n" `B.isPrefixOf` rest -> Right (Left "Git does not use this directory as the repository's working tree")
          | otherwise -> Left "Git did not describe the repository as expected"
    validFormat format = format `elem` ["files", "reftable", "--show-ref-format"]
    pathIn text = case B.stripSuffix "\n" text of
      Just path | not (B.null path) -> Right path
      _ -> Left "Git did not name the repository's directory"
    -- Its own is the @.git@ directory, or the one that the @.git@ file names.
    belongs path = runExceptT $ do
      let own = directory </> ".git"
          check p = ExceptT (first C.pack <$> X.permitFile (exclusions how) X.FollowLink p)
      check own
      isDirectory <- liftIO (doesDirectoryExist own)
      named <- if isDirectory then return (Just own) else liftIO (gitFile own)
      case named of
        Nothing -> throwError "Its .git cannot be read"
        Just place -> do
          check place
          check path
          same <- ExceptT (first C.pack <$> sameDirectory place path)
          unless same (throwError elsewhere)
    gitFile own = do
      content <- beginningOf 65536 own
      case C.dropWhileEnd (`elem` ("\r\n" :: String)) <$> B.stripPrefix "gitdir: " content of
        Just place | not (B.null place) -> fmap (directory </>) <$> fileName place
        _ -> return Nothing
    elsewhere = "Not a repository of its own: Git finds another one from here"

-- | The first bytes of a small file; none if it cannot be read.
beginningOf :: Int -> FilePath -> IO ByteString
beginningOf size path = either (const "" :: IOException -> ByteString) id <$> try (withBinaryFile path ReadMode (`B.hGet` size))

-- | Everything the dashboard shows about a repository, or the report of what could not be read. Nothing is taken from
-- a look that did not succeed as a whole.
measure :: Charset -> Looking -> FilePath -> IO (Either Report Reading)
measure charset looking@(Looking how byBytes) directory = runExceptT $ do
  Own place files <- told "Status location" (ownRepository looking directory OwnWorktree)
  reply <- ExceptT (query charset how directory SilentStderr PorcelainLines "Status"
    [ "status", "--porcelain=v2", "--branch", "--ahead-behind", "--untracked-files=normal", "--ignore-submodules=none" ]
    (const parseStatusSummary))
  headState <- readHeadState reply
  operations <- told "Status operations" (operationsAt place files)
  return $! Reading headState (summaryChanged reply) (summaryUnmerged reply) operations
  where
    told label = ExceptT . fmap (first (troubleReport charset label))

    -- Git writes a detached HEAD, one that it cannot follow and one outside of the branches in parentheses, and a
    -- branch can have such a name as well.
    readHeadState reply
      | not ("(" `B.isPrefixOf` branch || branch == "HEAD") = onBranch
      | otherwise = do
          target <- told "Status HEAD" (headTarget how directory)
          case target of
            Just ref | ref == "refs/heads/" <> branch -> onBranch
            Nothing | branch == "(detached)", summaryCommit reply /= "(initial)", summaryUpstream reply == Nothing ->
              DetachedHead <$> exactTag (summaryCommit reply)
            _ -> told "Status HEAD" (return (Left "HEAD is not what Git's status says, or not a branch"))
      where
        branch = summaryBranch reply
        onBranch
          | summaryCommit reply == "(initial)" = return (UnbornBranch branch)
          | Just distance <- summaryDistance reply = return (BornBranch branch (Compared distance))
          | Just _ <- summaryUpstream reply = return (BornBranch branch CannotCompare)
          | otherwise = do
              configured <- told "Status upstream" (upstreamConfigured byBytes directory branch)
              return (BornBranch branch (if configured then CannotCompare else NoUpstreamSet))

    exactTag commit = do
      let label = "Status exact tag"
          object = C.unpack commit
      tagged <- ExceptT (query charset how directory AnyStderr RefLines label ["tag", "--no-column", "--points-at", object] tagPresent)
      if tagged
        then Just <$> ExceptT (query charset how directory AnyStderr RefLines label
          ["describe", "--tags", "--exact-match", object] (const parseExactTag))
        else return Nothing
    tagPresent output bytes = do
      names <- parseTagList bytes
      if null names && streamHadBytes (capturedErr output)
        then Left "Git returned an empty exact-tag list with stderr output"
        else Right (not (null names))

    operationsAt place files = do
      found <- mapM (\marker -> markerFile how directory marker (place <> "/" <> fst marker)) (referenceMarkers ++ fileMarkers)
      -- MERGE_HEAD is a file in every format.
      asked <- if files then return [] else mapM (markerReference how directory) (filter ((/= "MERGE_HEAD") . fst) referenceMarkers)
      case concat <$> sequence (found ++ asked) of
        Left trouble -> return (Left trouble)
        Right operations -> runExceptT (nub <$> mapM (refine place) operations)

    -- Between the steps of a series only its list is left, and its first word says what it is a series of.
    refine place unfinished@(InProgress Sequence marker) = do
      name <- liftIO (fileName (place <> "/sequencer/todo"))
      start <- case name of
        Nothing -> return ""
        Just file -> do
          let path = directory </> file
          ExceptT (first C.pack <$> X.permitFile (exclusions how) X.FollowLink path)
          liftIO (beginningOf 64 path)
      return $ case C.words start of
        word : _ : _ | word `elem` ["pick", "p"] -> InProgress CherryPick marker
                     | word == "revert"          -> InProgress Revert marker
        _ -> unfinished
    refine _ unfinished = return unfinished

-- | Asks for a marker by its exact name, so that a branch or a tag of that name is not taken for it. Every Git that can
-- keep references elsewhere than in files knows this question.
markerReference :: Git -> FilePath -> Marker -> IO (Either Trouble [InProgress])
markerReference how directory (marker, operationKind) = do
  result <- git how directory ["show-ref", "--exists", marker]
  return $ case machineResponse result of
    Right (ExitSuccess, "")   -> Right [InProgress operationKind marker]
    Right (ExitFailure 2, "") -> Right []
    Right _ -> Left (validationContext result unclear)
    Left trouble -> Left (unclear <> ": " <> trouble)
  where unclear = "Git could not say whether there is a " <> marker

-- | The reference HEAD names; none when it is detached.
headTarget :: Git -> FilePath -> IO (Either Trouble (Maybe ByteString))
headTarget how directory = do
  result <- git how directory ["symbolic-ref", "--quiet", "HEAD"]
  return $ case machineResponse result of
    Right (ExitSuccess, text) | Just ref <- B.stripSuffix "\n" text, validFullRef ref -> Right (Just ref)
    Right (ExitFailure 1, _) | silentReply result -> Right Nothing
    Right _ -> Left (validationContext result "Git did not say what HEAD is")
    Left trouble -> Left trouble

-- | Whether a branch has a branch to merge from configured. A remote alone is only a preference. An empty value takes
-- back the ones before it. The name is compared here and not passed on, because not every locale can do that exactly.
-- The Git is one that matches bytes.
upstreamConfigured :: Git -> FilePath -> ByteString -> IO (Either Trouble Bool)
upstreamConfigured how directory branch =
  askingConfigValidated ConfigRecords how directory ["-z", "--get-regexp", "^branch\\..*\\.merge$"] False values
  where
    values text = do
      entries <- parseConfigRecords text
      if null entries || not (all (wellFormed . fst) entries)
        then Left "Git config returned invalid branch settings"
        else Right (any (maybe False (not . B.null) . snd) (take 1 (reverse (filter ((== "branch." <> branch <> ".merge") . fst) entries))))
    wellFormed key = "branch." `B.isPrefixOf` key && ".merge" `B.isSuffixOf` key

-- | Whether a command may say something on stderr and still be believed. The status leaves out what it could not read,
-- says so there and ends successfully.
data Stderr = SilentStderr | AnyStderr
  deriving Eq

-- | Required data always comes from a successfully read machine stream.
query :: Charset -> Git -> FilePath -> Stderr -> MachineFormat -> String -> [String] -> (Captured -> ByteString -> Either Trouble a)
      -> IO (Either Report a)
query charset how directory allowed format label arguments validate = do
  result <- git how directory (map C.pack arguments)
  let report = commandReport charset label (machineFailureDiagnostics format result)
      withheld = commandReport charset label (machineFailureDiagnostics OpaqueFacts result)
      unavailable diagnostic reasons compactReasons =
        let context = filter ((/= OperationCause) . causeSource) (explanations diagnostic)
        in Left diagnostic { resultState = Failed, summary = reasons ++ summary diagnostic, detail = reasons ++ detail diagnostic
                       , explanations = map operationCause compactReasons ++ context }
  return $ case result of
    Exited ExitSuccess output
      | resultState report == SucceededWithWarning ->
          unavailable report ["Status data unavailable (capture incomplete)"] ["Unavailable (capture incomplete)"]
      | Just bytes <- completeStdout output ->
          let suspect = [ "Status may be incomplete: Git wrote to stderr" | allowed == SilentStderr, streamHadBytes (capturedErr output) ]
          in case validate output bytes of
               Right value | null suspect -> Right value
                           | otherwise -> unavailable withheld suspect suspect
               Left reason -> let text = C.unpack reason : suspect in unavailable withheld text text
      | otherwise -> unavailable report ["Git returned no complete status data"] ["Git returned no complete status data"]
    _ -> Left report
