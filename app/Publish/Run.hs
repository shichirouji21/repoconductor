{-# LANGUAGE OverloadedStrings #-}

-- | Carrying out a confirmed plan in one repository. This is the only place where Commit & Push changes anything.
module Publish.Run (publish, publishReporting) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (toLower)
import qualified Data.Set as Set
import Capture (CommandResult(..), Captured(..), InputStatus(..), MachineFormat(..))
import System.Exit (ExitCode(..))
import Publish.Decide
import Publish.Git
import Publish.Model
import Publish.Parse

-- | Looks at the repository again, and only if it is still as confirmed commits, checks the commit and pushes it.
-- Nothing is ever taken back but the files this function itself has put into the index.
publish :: Git -> Inclusion -> ByteString -> FilePath -> Plan -> IO Outcome
publish = publishReporting (\_ _ -> return ())

type Mutation = String -> [ByteString] -> ByteString -> IO CommandResult

publishReporting :: (String -> CommandResult -> IO ()) -> Git -> Inclusion -> ByteString -> FilePath -> Plan -> IO Outcome
publishReporting report acquired inclusion message directory plan = do
  fresh <- decide inclusion <$> observe how directory
  case changedSince plan fresh of
    []
      | null (planChanges plan) -> push mutate how directory plan Nothing
      | otherwise               -> commit mutate how message directory plan
    differences -> return (ChangedSince differences)
  where
    how = forPlan acquired plan
    mutate label arguments input = do
      command <- gitAction how directory arguments input
      report label command
      return command

commit :: Mutation -> Git -> ByteString -> FilePath -> Plan -> IO Outcome
commit mutate how message directory plan = do
  prepared <- if null added then return Nothing else
    Just <$> mutate "Index add" ["update-index", "--add", "-z", "--stdin"] (nulTerminated added)
  case prepared of
    Just result
      | incompleteFeed result -> IncompleteIndexInput Nothing (complaint result) <$> readStaging
      | not (succeeded result) -> return (NotCommitted (complaint result) [])
    _ -> do
      result <- mutate "Commit" ["commit", "-a", "-m", message] ""
      after <- commitAt how directory "HEAD"
      let headNow = either (const Nothing) Just after
          outcome staging = case commitResult (succeeded result) (planHead plan) headNow of
            CommitCreated new   -> push mutate how directory plan (Just new)
            CommitNotCreated    -> return (NotCommitted (complaint result) (stagingCandidates staging))
            CommitContradicts _ ->
              let why = either (\problem -> complaint result <> "\nCould not read HEAD: " <> problem)
                               (const (complaint result)) after
              in return (CommitUnclear (succeeded result) headNow why staging)
      -- Only while HEAD is where it was: otherwise the files may be in a commit, and taking them out of the index
      -- would stage their deletion. Then the outcome names those that are staged.
      case headNow of
        Just now | now == planHead plan && not (null added) -> do
          reverted <- mutate "Index cleanup" ["update-index", "--force-remove", "-z", "--stdin"] (nulTerminated added)
          if incompleteFeed reverted then do
            previous <- outcome (Staged [])
            IncompleteIndexInput (Just previous) (complaint reverted) <$> readStaging
          else outcome (Staged (if succeeded reverted then [] else added))
        _ -> stillStaged >>= outcome
  where
    added = [changePath change | change <- planChanges plan, changeOrigin change == FromUntracked]
    readStaging = do
      listing <- readback PathReadback how directory ["ls-files", "-z", "--cached", "--stage"] parseStagedPaths
      return $ case listing of
        Left reason -> PossiblyStaged added reason
        Right paths -> Staged (filter (`Set.member` Set.fromList paths) added)
    stillStaged
      | null added = return (Staged [])
      | otherwise = do
          listing <- readback PathReadback how directory
            ["diff-index", "--cached", "--raw", "-z", "--no-abbrev", "--no-renames", "--ignore-submodules=none", "HEAD", "--"]
            parseIndex
          return $ case listing of
            Left reason -> PossiblyStaged added reason
            Right changes -> Staged (filter (`elem` map treePath changes) added)
    parseIndex bytes = case parseRawChanges bytes of
      Right changes -> Right changes
      Left _ -> Left "Git diff-index returned invalid index data"

-- A launch failure could not have consumed a prefix. A running process, even
-- one that reported exit 0, may have applied part of an unfinished feed.
incompleteFeed :: CommandResult -> Bool
incompleteFeed (Exited _ captured) = inputStatus captured /= Fed
incompleteFeed _                  = False

-- | Pushes the new commit, or else the confirmed HEAD, as the one thing that moves: one commit to one branch.
push :: Mutation -> Git -> FilePath -> Plan -> Maybe CommitId -> IO Outcome
push mutate how directory plan new = do
  made <- traverse (inspect how directory (planHead plan)) new
  addresses <- readAddresses how directory (planRemote plan)
  submodules <- submodulePolicy how directory
  headTarget <- askingIfAnyAs RefLines how directory ["symbolic-ref", "--quiet", "HEAD"]
  points <- commitAt how directory (planBranch plan)
  let now = BeforePush
        { checkedOut = (\ref -> if B.null ref then Nothing else Just (line ref)) <$> headTarget
        , branchCommit = points, addressesNow = pushAddresses <$> addresses }
      target = maybe (planHead plan) id new
  case obstacles plan target made now ++ either ((: []) . CannotCheck) (const []) submodules of
    [] -> do
      result <- mutate "Push"
        [ "push", "--no-follow-tags", "--recurse-submodules=" <> either (const "check") id submodules, "--"
        , planRemote plan, target <> ":" <> planRemoteBranch plan ] ""
      if succeeded result
        then return (Published new (planExisting plan))
        else NotPushed new (PushFailed (complaint result)) <$> ahead
    found -> NotPushed new (HeldBack found) <$> ahead
  where
    ahead = do
      readback CountReadback how directory ["rev-list", "--count", planUpstream plan <> ".." <> planBranch plan] $ \text ->
        case parseCount (C.strip text) of
          Just count -> Right count
          _ -> Left "Git rev-list returned an invalid ahead count"

parseCount :: ByteString -> Maybe Int
parseCount digits
  | B.length digits <= length (show (maxBound :: Int))
  , C.all (\char -> char >= '0' && char <= '9') digits
  , Just (number, rest) <- C.readInteger digits
  , B.null rest, number <= toInteger (maxBound :: Int) = Just (fromInteger number)
  | otherwise = Nothing

readback :: MachineFormat -> Git -> FilePath -> [ByteString] -> (ByteString -> Either Trouble a) -> IO (Either Trouble a)
readback format how directory arguments validate = do
  result <- git how directory arguments
  return $ case machineResponse result of
    Right (ExitSuccess, text) -> case validate text of
      Right value -> Right value
      Left reason -> Left (validationContext result reason)
    _ -> Left (readbackComplaint format result)

-- | The commit as it really is, compared with the HEAD it was meant to follow.
inspect :: Git -> FilePath -> CommitId -> CommitId -> IO NewCommit
inspect how directory before new = do
  parents <- askingValidatedAs ObjectLines how directory ["rev-list", "--parents", "--max-count=1", new] parseParents
  -- A submodule's own settings can hide its changes here, so none may be ignored.
  paths <- askingValidatedAs PathReadback how directory
    ["diff-tree", "-r", "--raw", "-z", "--no-abbrev", "--no-renames", "--ignore-submodules=none", before, new] parseRawChanges
  return NewCommit
    { commitParents = parents
    , commitPaths = do
        changes <- paths
        return [ (Change (treePath change) kind InIndex, isSubmoduleMode (newMode change))
               | change <- changes, Just kind <- [kindBetween (oldMode change) (newMode change)] ]
    }
  where
    parseParents text = case map C.words (C.lines text) of
      [commitId : parents] | commitId == new, all validObjectId parents -> Right parents
      _ -> Left "Git rev-list returned an invalid parent list"

-- | No push moves another repository. Where the configuration asks for more than nothing with submodules, Git at least
-- checks that the submodule commits are published. The last setting counts, as it does for Git.
submodulePolicy :: Git -> FilePath -> IO (Either Trouble ByteString)
submodulePolicy how directory = do
  settings <- askingConfigValidated ConfigRecords how directory
    ["-z", "--get-regexp", "^(push\\.recursesubmodules|submodule\\.recurse)$"]
    [] policyRecords
  return ((\entries -> if all (off . snd) (take 1 (reverse entries)) then "no" else "check") <$> settings)
  where
    policyRecords reply = do
      entries <- parseConfigRecords reply
      if not (null entries) && all ((`elem` ["push.recursesubmodules", "submodule.recurse"]) . fst) entries
        then Right entries
        else Left "Git config returned invalid submodule policy records"
    off value = fmap (C.map toLower) value `elem` map Just ["no", "false", "off", "0", ""]

commitAt :: Git -> FilePath -> Ref -> IO (Either Trouble CommitId)
commitAt how directory name =
  askingValidatedAs ObjectLines how directory ["rev-parse", "--verify", "--quiet", name <> "^{commit}"] parseObject
  where
    parseObject text = case C.lines text of
      [object] | validObjectId object -> Right object
      _ -> Left "Git rev-parse returned an invalid commit ID"

nulTerminated :: [ByteString] -> ByteString
nulTerminated = B.concat . map (<> "\0")
