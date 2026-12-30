{-# LANGUAGE OverloadedStrings #-}

-- | Carrying out a confirmed plan in one repository. This is the only place where Commit & Push changes anything.
module Publish.Run (publish, publishReporting, Authority(..), Write(..)) where

import Control.Exception (Exception, catch, throwIO, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Concurrency (tryJob)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (toLower)
import qualified Data.Set as Set
import Capture (CommandResult(..), Captured(..), InputStatus(..), LostChild(..), MachineFormat(..))
import System.Exit (ExitCode(..))
import qualified Exclusions as X
import Publish.Decide
import Publish.Git
import Publish.Model
import Publish.Parse

-- | Looks at the repository again, and only if it is still as confirmed commits, checks the commit and pushes it.
-- Nothing is ever taken back but the files this function itself has put into the index.
publish :: Git -> Inclusion -> ByteString -> FilePath -> Plan -> IO Outcome
publish acquired inclusion message directory plan = do
  effect <- newIORef NotStarted
  fst <$> publishReporting effect (\_ _ -> return ()) (Authority permit (const permit) (const (return ()))) inclusion message directory plan
  where permit = forAction acquired directory

-- | What allows one job to look and to write. It is told of every own write, so that it can tell the job's changes
-- from those of others.
data Authority = Authority
  { observing :: IO (Either Trouble Git)
  , allowing  :: Write -> IO (Either Trouble Git)
  , wroteTo   :: Write -> IO ()
  }

data Write = IndexWrite | CommitWrite | PushWrite

data Stage = Adding | Committing | Cleaning Outcome | Sending (Maybe CommitId)

writes :: Stage -> Write
writes stage = case stage of
  Adding -> IndexWrite
  Committing -> CommitWrite
  Cleaning _ -> IndexWrite
  Sending _ -> PushWrite

type Mutation = Stage -> [ByteString] -> ByteString -> IO CommandResult

data Refusal = Refusal Trouble deriving Show
instance Exception Refusal

-- | The reference belongs to this job only. It follows the last effect that
-- could be established, even when a later query or callback throws, and it is
-- still there for a job that is stopped from outside. The second result is a
-- reason why nothing may be started after this job.
publishReporting :: IORef (Trouble -> Outcome) -> (String -> CommandResult -> IO ()) -> Authority
                 -> Inclusion -> ByteString -> FilePath -> Plan -> IO (Outcome, Maybe String)
publishReporting lastEffect report authority inclusion message directory plan = do
  let record = writeIORef lastEffect
      permitted = (>>= either (throwIO . Refusal) (return . (`forPlan` plan)))
      failure why = ($ why) <$> readIORef lastEffect
      uncertain why = PossiblyStaged added why
      hold new why = NotPushed new (HeldBack [CannotCheck why]) (Left why)
      remember stage = case stage of
        Adding -> \why -> IndexUncertain Nothing why added
        Committing -> \why -> UncertainCommit why added
        Cleaning prior -> \why -> IndexUncertain (Just prior) why added
        Sending new -> \why -> NotPushed new (PushFailed why) (Left why)
      mutate stage arguments input = do
        acting <- permitted (allowing authority (writes stage))
        case stage of
          Sending _ -> do
            local <- forObservation acting
            addresses <- readAddresses local directory (planRemote plan)
            case pushAddresses <$> addresses of
              Right found | found == planPushAddresses plan -> return ()
              Right _ -> throwIO (Refusal "Cannot verify the confirmed push destinations")
              Left why -> throwIO (Refusal why)
          _ -> return ()
        prior <- readIORef lastEffect
        record (remember stage)
        let ended result = do
              case stage of
                Committing -> record (\why -> CommitUnclear (succeeded result) Nothing why (uncertain why))
                Sending new | succeeded result -> record (const (Published new (planExisting plan)))
                            | otherwise -> record (\why -> NotPushed new (PushFailed (complaint result)) (Left why))
                _ -> return ()
              report (label stage) result
        -- The command can have ended and still have left a writer behind. Then its result is all there is to say.
        let checked = case stage of
              Adding -> withOperands X.LinkEntry directory added acting
              Cleaning _ -> withOperands X.LinkEntry directory added acting
              _ -> acting
        result <- gitAction checked directory arguments input
          `catch` \problem@(LostChild _ known) -> mapM_ ended known >> throwIO problem
        case result of
          LaunchFailed reason -> record prior >> throwIO (Refusal (C.pack reason))
          NoProgram _ -> record prior >> throwIO (Refusal (complaint result))
          Exited _ _ -> wroteTo authority (writes stage) >> ended result
        return result
      run = do
        local <- permitted (observing authority) >>= forObservation
        fresh <- decide inclusion <$> observe local directory
        let publishCommit new = do
              record (hold new)
              push mutate local directory plan new
        case changedSince plan fresh of
          [] | null (planChanges plan) -> publishCommit Nothing
             | otherwise -> commit mutate publishCommit record local message directory plan
          differences -> return (ChangedSince differences)
  result <- try (tryJob (run `catch` (\(Refusal why) -> failure why)))
  case result of
    Left (LostChild why _) -> (\outcome -> (outcome, Just why)) <$> failure (C.pack ("RepoConductor " ++ why))
    Right answer -> (\outcome -> (outcome, Nothing)) <$> either (failure . C.pack) return answer
  where
    added = additions plan
    label Adding = "Index add"
    label Committing = "Commit"
    label (Cleaning _) = "Index cleanup"
    label (Sending _) = "Push"

additions :: Plan -> [Path]
additions plan = [changePath change | change <- planChanges plan, changeOrigin change == FromUntracked]

commit :: Mutation -> (Maybe CommitId -> IO Outcome) -> ((Trouble -> Outcome) -> IO ())
       -> Git -> ByteString -> FilePath -> Plan -> IO Outcome
commit mutate publishCommit record how message directory plan = do
  prepared <- if null added then return Nothing else
    Just <$> mutate Adding ["update-index", "--add", "-z", "--stdin"] (nulTerminated added)
  case prepared of
    Just result
      | incompleteFeed result -> IncompleteIndexInput Nothing (complaint result) <$> readStaging
      | not (succeeded result) -> do
          -- The command can have written the index before it failed.
          staging <- readStaging
          return $ case staging of
            Staged [] -> NotCommitted (complaint result) []
            _ -> IndexFailed Nothing (complaint result) staging
    _ -> do
      result <- mutate Committing ["commit", "-a", "-m", message] ""
      after <- commitAt how directory "HEAD"
      let headNow = either (const Nothing) Just after
          outcome staging = case commitResult (succeeded result) (planHead plan) headNow of
            CommitCreated new   -> publishCommit (Just new)
            CommitNotCreated    -> return (NotCommitted (complaint result) (stagingCandidates staging))
            CommitContradicts _ ->
              let why = either (\problem -> complaint result <> "\nCould not read HEAD: " <> problem)
                               (const (complaint result)) after
              in return (CommitUnclear (succeeded result) headNow why staging)
      -- Only while HEAD is where it was: otherwise the files may be in a commit, and taking them out of the index
      -- would stage their deletion. Then the outcome names those that are staged.
      case headNow of
        Just now | now == planHead plan && not (null added) -> do
          previous <- outcome (Staged [])
          record (\why -> IndexUncertain (Just previous) why added)
          reverted <- mutate (Cleaning previous) ["update-index", "--force-remove", "-z", "--stdin"] (nulTerminated added)
          if incompleteFeed reverted then do
            IncompleteIndexInput (Just previous) (complaint reverted) <$> readStaging
          else if succeeded reverted then outcome (Staged []) else do
            staging <- readStaging
            case staging of
              Staged _ -> outcome staging
              PossiblyStaged _ _ -> return (IndexFailed (Just previous) (complaint reverted) staging)
        _ -> stillStaged >>= outcome
  where
    added = additions plan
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
      result <- mutate (Sending new)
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
