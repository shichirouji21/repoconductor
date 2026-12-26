{-# LANGUAGE OverloadedStrings #-}

-- | The target of a menu action is fixed before the first Git lookup.
-- Filesystem checks can subsequently veto that target, never replace it.
module GitJobs (Targets, freeze, authorize, current, discover, execute, scheduled, Check) where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Char8 as C
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Capture (CommandResult)
import Concurrency (tryJob)
import Dashboard (RepoAction(..), switchArguments)
import GitBinding (Binding, inputs, snapshot, store, validateFor)
import GitOverlap (Overlap, keys, recursive)
import Measure (Scope(..))
import Publish.Git (Git, asBytes, beforeMutation, forAction, forObservation, gitAction, guardedBy)
import Publish.Model (Trouble)
import Tags.Format (Stamp)
import qualified Taggy

type Check = ExceptT Trouble IO
data Target = Target Binding (IO (Either Trouble ())) (IORef (Maybe Trouble))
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
            original <- ExceptT (snapshot path)
            refusal <- liftIO (newIORef Nothing)
            let inspect = do
                  ExceptT permission
                  now <- ExceptT (snapshot path)
                  unless (original == now) (throwError "Repository identity changed since selection")
                check = do
                  prior <- readIORef refusal
                  case prior of
                    Just why -> return (Left why)
                    Nothing -> do
                      result <- runExceptT inspect
                      either (writeIORef refusal . Just) (const (return ())) result
                      return result
            return (Target original check refusal)
      result <- tryJob (runExceptT begin)
      return (path, either (Left . C.pack) id result)

target :: Targets -> FilePath -> Either Trouble Target
target (Targets selected) path = Map.findWithDefault (Left "No such selection") path selected

current :: Targets -> FilePath -> Check ()
current selected path = ExceptT $ either (return . Left) (\(Target _ check _) -> check) (target selected path)

authorize :: Targets -> Git -> Scope -> FilePath -> Check Git
authorize selected acquired scope path = do
  Target binding check refusal <- ExceptT (return (target selected path))
  ExceptT check
  before <- ExceptT (inputs binding)
  let guarded = guardedBy check acquired
      unchanged = runExceptT $ do
        now <- ExceptT (inputs binding)
        unless (before == now) (throwError "Git branch, index or destination settings changed during the check")
  looking <- liftIO (forObservation guarded)
  observed <- liftIO (validateFor scope looking path binding)
  case observed of
    Left why -> liftIO (writeIORef refusal (Just why)) >> throwError why
    Right () -> return ()
  acting <- ExceptT (forAction guarded path)
  ExceptT check
  return (beforeMutation unchanged acting)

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
  acting <- authorize selected how (scopeFor action) path
  local <- liftIO (forObservation acting)
  now <- ExceptT (recursive local path action)
  unless (expected == now) (throwError "The repositories this action can change have changed")
  arguments <- case action of
    Fetch -> return ["fetch"]
    Pull -> return ["pull"]
    Switch branch -> liftIO (mapM asBytes (switchArguments branch))
    _ -> throwError "Not a built-in Git action"
  current selected path
  liftIO (gitAction acting path arguments "")

-- Include recursive stores even if the child has no row of its own.
-- A receiver alone does not group unrelated publishers.
scheduled :: Targets -> Bool -> FilePath -> Overlap -> IO a -> (FilePath, Maybe Stamp, Set.Set Stamp, IO a)
scheduled selected@(Targets allTargets) publication path overlap job = case target selected path of
  Left _ -> (path,Nothing,Set.empty,job)
  Right (Target binding _ _) ->
    let primary = store binding
        selectedKeys = Set.fromList [store value | Right (Target value _ _) <- Map.elems allTargets]
        additional | publication = Set.intersection selectedKeys (keys overlap)
                   | otherwise = keys overlap
    in (path,Just primary,Set.insert primary additional,job)
