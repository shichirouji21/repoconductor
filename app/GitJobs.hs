{-# LANGUAGE OverloadedStrings #-}

-- | The target of a menu action is fixed before the first Git lookup.
-- Filesystem checks can subsequently veto that target, never replace it.
module GitJobs (Targets, freeze, authorize, authority, current, unmoved, discover, execute, scheduled, Check) where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Char8 as C
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Capture (CommandResult)
import Concurrency (Job(..), tryJob)
import Dashboard (RepoAction(..), switchArguments)
import GitBinding (Binding, adminPath, commonPath, snapshot, store, validateFor)
import GitEvidence (Evidence, Part(..), elsewhere, gather, holds, wrote)
import GitOverlap (Overlap, Reached(..), keys, recursive, recursiveWith)
import GitReach (Store(..), reached)
import Measure (Scope(..))
import Publish.Git (Git, exclusions, asBytes, beforeMutation, contacting, forAction, forObservation, forStore, gitAction, guardedBy)
import Publish.Model (Ref, Trouble)
import Publish.Run (Authority(..), Write(..))
import Tags.Format (Stamp)
import qualified Taggy

type Check = ExceptT Trouble IO
-- What was chosen, the check that keeps its first refusal, that refusal, and
-- the bare comparison with the directory as it is.
data Target = Target Binding (IO (Either Trouble ())) (IORef (Maybe Trouble)) (IO (Either Trouble ()))
newtype Targets = Targets (Map.Map FilePath (Either Trouble Target))

freeze :: Taggy.Scan -> (FilePath -> IO (Either String ())) -> [FilePath] -> IO Targets
freeze scan permit paths = Targets . Map.fromList <$> mapM bind paths
  where
    bind path = do
      let permission = do
            allowed <- permit path
            case allowed of
              Left why -> return (Left (C.pack why))
              Right () -> do
                verified <- Taggy.verify scan path
                return (either (const (Left "Selected directory changed or unavailable")) Right verified)
          begin = do
            ExceptT permission
            original <- ExceptT (snapshot (Taggy.exclusions scan) path)
            refusal <- liftIO (newIORef Nothing)
            let inspect = do
                  ExceptT permission
                  now <- ExceptT (snapshot (Taggy.exclusions scan) path)
                  unless (original == now) (throwError "Repository identity changed since selection")
                check = do
                  prior <- readIORef refusal
                  case prior of
                    Just why -> return (Left why)
                    Nothing -> do
                      result <- runExceptT inspect
                      either (writeIORef refusal . Just) (const (return ())) result
                      return result
            return (Target original check refusal (runExceptT inspect))
      result <- tryJob (runExceptT begin)
      return (path, either (Left . C.pack) id result)

target :: Targets -> FilePath -> Either Trouble Target
target (Targets selected) path = Map.findWithDefault (Left "No such selection") path selected

current :: Targets -> FilePath -> Check ()
current selected path = ExceptT $ either (return . Left) (\(Target _ check _ _) -> check) (target selected path)

-- | Whether this is the directory that was chosen. It allows nothing, because
-- the action can have been refused for another reason or before.
unmoved :: Targets -> FilePath -> Check ()
unmoved selected path = ExceptT $ either (return . Left) (\(Target _ _ _ inspect) -> inspect) (target selected path)

-- | Permission to look, and to take part in the plan for a batch. It does not
-- cover a write: see 'authority'.
authorize :: Targets -> Git -> Scope -> FilePath -> Check Git
authorize selected = authorizeWhile selected (return (Right ()))

-- The condition holds around every Git call that is made with the result.
authorizeWhile :: Targets -> IO (Either Trouble ()) -> Git -> Scope -> FilePath -> Check Git
authorizeWhile selected condition acquired scope path = do
  Target binding owner refusal _ <- ExceptT (return (target selected path))
  let check = owner >>= either (return . Left) (const condition)
  ExceptT check
  let guarded = guardedBy check acquired
  looking <- liftIO (forObservation guarded)
  observed <- liftIO (validateFor scope looking path binding)
  case observed of
    Left why -> liftIO (writeIORef refusal (Just why)) >> throwError why
    Right () -> return ()
  acting <- ExceptT (forAction guarded path)
  ExceptT check
  return acting

-- | Permission for the writes of one job that has been admitted. The evidence
-- is taken before the first question and stays the measure for the whole job.
-- Git is asked about the owner and the policy once, before the job looks at
-- anything else. What it answered stays true for as long as the evidence
-- holds, so nothing has to be asked between the last look at the working tree
-- and the first write.
authority :: Targets -> Git -> Scope -> FilePath -> [Ref] -> IO Authority
authority selected how scope path references = do
  slot <- newIORef Nothing
  granted <- newIORef Nothing
  let evidence :: Check Evidence
      evidence = liftIO (readIORef slot) >>= maybe begin return
      begin = do
        Target binding owner _ _ <- ExceptT (return (target selected path))
        ExceptT owner
        looking <- liftIO (forObservation (guardedBy owner how))
        first <- ExceptT (gather looking path binding references)
        liftIO (writeIORef slot (Just first))
        return first
      -- A mismatch stays, even if the files return to what they were.
      sticky result = do
        case (result, target selected path) of
          (Left why, Right (Target _ _ refusal _)) -> writeIORef refusal (Just why)
          _ -> return ()
        return result
      held parts = runExceptT (evidence >>= ExceptT . holds parts) >>= sticky
      -- Only an own write to the index depends on the index.
      permit = runExceptT $ do
        _ <- evidence
        before <- liftIO (readIORef granted)
        case before of
          Just acting -> current selected path >> ExceptT (held always) >> return acting
          Nothing -> do
            acting <- authorizeWhile selected (held always) how scope path
            liftIO (writeIORef granted (Just acting))
            return acting
      always = [Settings, Checkout, References]
      written write = case write of
        IndexWrite -> [Index]
        CommitWrite -> [Index, References]
        PushWrite -> [References]
      required write = case write of
        PushWrite -> []
        _ -> [Index]
  return Authority
    { observing = permit
    , allowing = \write -> fmap (beforeMutation (held (required write))) <$> permit
    , wroteTo = \write -> do
        settled <- runExceptT (evidence >>= ExceptT . wrote (written write)) >>= sticky
        either (const (return ())) (writeIORef slot . Just) settled
    }

scopeFor :: RepoAction -> Scope
scopeFor Fetch = OwnRepository
scopeFor _ = OwnWorktree

discover :: Targets -> Git -> RepoAction -> FilePath -> Check Overlap
discover selected how action path = do
  acting <- authorize selected how (scopeFor action) path
  local <- liftIO (forObservation acting)
  membership <- ExceptT (recursive local path action)
  current selected path
  return membership

execute :: Targets -> Git -> RepoAction -> FilePath -> Overlap -> Check CommandResult
execute selected how action path expected = do
  permitted <- liftIO (authority selected how (scopeFor action) path [])
  acting <- ExceptT (observing permitted)
  local <- liftIO (forObservation acting)
  let same = () <$ ExceptT (observing permitted)
  (now, ready) <- ExceptT (recursiveWith (transports same local acting action path) local path action)
  unless (expected == now) (throwError "The repositories this action can change have changed")
  arguments <- case action of
    Fetch -> return ["fetch"]
    Pull -> return ["pull"]
    Switch branch -> liftIO (mapM asBytes (switchArguments branch))
    _ -> throwError "Not a built-in Git action"
  current selected path
  liftIO (gitAction ready path arguments "")

-- | The permission for a job in which Git can go on to submodules by itself. Each of those that it can contact is asked
-- what the selected repository was asked: whether its settings want a prompt, and whether they allow the SSH command that
-- we supply. That one would replace theirs, for it goes to all of them. Their settings are compared again right before
-- the launch, as those of the selected repository are.
--
-- Settings that cannot be read stop the job only if Git can go there. The check that is passed in comes first then: if the
-- job's own evidence does not hold any more, that is the reason.
transports :: Check () -> Git -> Git -> RepoAction -> FilePath -> Reached -> Check Git
transports same local acting action path found
  | null (submodules found) && null (possible found) = return acting
  | otherwise = do
      top <- ExceptT (snapshot (exclusions local) path)
      selected <- known top
      others <- mapM known (Map.elems (Map.fromList [(adminPath binding, binding) | binding <- submodules found]))
      let judge = either Left (forStore acting . fst) . snd
          contacted = reached action (fst selected) (map fst others)
      _ <- either throwError return (snd selected)
      judged <- either (throwError . ("A submodule: " <>)) return (mapM judge (filter ((`elem` contacted) . fst) others))
      -- One that has not been asked is not known, even if it shares its data with one that has.
      let strangers = [binding | binding <- possible found, adminPath binding `notElem` map adminPath (submodules found)]
          unchanged = runExceptT (sequence_ [ExceptT still | (_, Right (_, still)) <- selected : others])
      beforeMutation unchanged <$> liftIO (contacting (all fst judged && null strangers) (concatMap snd judged) acting)
  where
    known binding = do
      answer <- ExceptT (elsewhere local path binding)
      either (const same) (const (return ())) answer
      return (Store (nub [adminPath binding, commonPath binding]) (either (const Nothing) (Just . fst) answer), answer)

-- Include recursive stores even if the child has no row of its own.
-- A receiver alone does not group unrelated publishers.
scheduled :: Targets -> Bool -> FilePath -> Overlap -> IO (a, Maybe String) -> (Bool -> IO a) -> Job FilePath Stamp a
scheduled selected@(Targets allTargets) publication path overlap = case target selected path of
  Left _ -> Job path Nothing Set.empty
  Right (Target binding _ _ _) ->
    let primary = store binding
        selectedKeys = Set.fromList [store value | Right (Target value _ _ _) <- Map.elems allTargets]
        additional | publication = Set.intersection selectedKeys (keys overlap)
                   | otherwise = keys overlap
    in Job path (Just primary) (Set.insert primary additional)
