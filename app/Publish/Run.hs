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
      listing <- readback PathReadback how directory ["ls-files", "-z", "--cached", "--stage"]
      return $ case listing >>= parseStagedPaths of
        Left reason -> PossiblyStaged added reason
        Right paths -> Staged (filter (`Set.member` Set.fromList paths) added)
    stillStaged
      | null added = return (Staged [])
      | otherwise = do
          listing <- readback PathReadback how directory
            ["diff-index", "--cached", "--raw", "-z", "--no-abbrev", "--no-renames", "--ignore-submodules=none", "HEAD", "--"]
          return $ case listing of
            Left reason -> PossiblyStaged added reason
            Right bytes
              | B.null bytes -> Staged []
              | B.last bytes == 0, Right changes <- parseRawChanges bytes
              , all (not . B.null . treePath) changes -> Staged (filter (`elem` map treePath changes) added)
              | otherwise -> PossiblyStaged added "Git diff-index returned invalid index data"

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
      response <- readback CountReadback how directory ["rev-list", "--count", planUpstream plan <> ".." <> planBranch plan]
      return $ response >>= \text -> case parseCount (C.strip text) of
        Just count -> Right count
        _ -> Left "Git rev-list returned an invalid ahead count"

parseCount :: ByteString -> Maybe Int
parseCount digits
  | B.length digits <= length (show (maxBound :: Int))
  , C.all (\char -> char >= '0' && char <= '9') digits
  , Just (number, rest) <- C.readInteger digits
  , B.null rest, number <= toInteger (maxBound :: Int) = Just (fromInteger number)
  | otherwise = Nothing

readback :: MachineFormat -> Git -> FilePath -> [ByteString] -> IO (Either Trouble ByteString)
readback format how directory arguments = do
  result <- git how directory arguments
  return $ case machineResponse result of
    Right (ExitSuccess, text) -> Right text
    _ -> Left (readbackComplaint format result)

-- | The commit as it really is, compared with the HEAD it was meant to follow.
inspect :: Git -> FilePath -> CommitId -> CommitId -> IO NewCommit
inspect how directory before new = do
  parents <- askingAs ObjectLines how directory ["rev-list", "--parents", "--max-count=1", new]
  -- A submodule's own settings can hide its changes here, so none may be ignored.
  paths <- askingAs PathReadback how directory
    ["diff-tree", "-r", "--raw", "-z", "--no-abbrev", "--no-renames", "--ignore-submodules=none", before, new]
  return NewCommit
    { commitParents = drop 1 . C.words <$> parents
    , commitPaths = do
        changes <- parseRawChanges =<< paths
        return [ (Change (treePath change) kind InIndex, isSubmoduleMode (newMode change))
               | change <- changes, Just kind <- [kindBetween (oldMode change) (newMode change)] ]
    }

-- | No push moves another repository. Where the configuration asks for more than nothing with submodules, Git at least
-- checks that the submodule commits are published. The last setting counts, as it does for Git.
submodulePolicy :: Git -> FilePath -> IO (Either Trouble ByteString)
submodulePolicy how directory = do
  settings <- askingConfig how directory
    ["-z", "--get-regexp", "^(push\\.recursesubmodules|submodule\\.recurse)$"]
  return ((\text -> if all (off . snd) (take 1 (reverse (parseConfig text))) then "no" else "check") <$> settings)
  where
    off value = fmap (C.map toLower) value `elem` map Just ["no", "false", "off", "0", ""]

commitAt :: Git -> FilePath -> Ref -> IO (Either Trouble CommitId)
commitAt how directory name =
  fmap line <$> askingAs ObjectLines how directory ["rev-parse", "--verify", "--quiet", name <> "^{commit}"]

nulTerminated :: [ByteString] -> ByteString
nulTerminated = B.concat . map (<> "\0")
