{-# LANGUAGE ScopedTypeVariables #-}

module Concurrency (jobLimit, Job(..), runBatch, runBounded, runExclusive, tryJob) where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (async, cancel, mapConcurrently_, poll, waitAnyCatch, waitCatch)
import Control.Exception (SomeAsyncException, SomeException, fromException, mask, onException, throwIO, tryJust, uninterruptibleMask_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import Data.Set (Set)
import Capture (LostChild(..))

jobLimit :: IO Int
jobLimit = max 4 . (* 2) <$> getNumCapabilities

-- The exception text may include the command or its environment.
tryJob :: IO a -> IO (Either String a)
tryJob action = tryJust synchronous action
  where
    synchronous (problem :: SomeException) = case fromException problem :: Maybe SomeAsyncException of
      Just _  -> Nothing
      Nothing -> Just "Unexpected failure while running this job"

-- | The part of one repository in a batch.
data Job k owner a = Job
  { jobKey     :: k
  , jobPrimary :: Maybe owner           -- ^ jobs with the same one keep their order
  , jobClaims  :: Set owner             -- ^ no two running jobs have one in common
  , jobWork    :: IO (a, Maybe String)  -- ^ its outcome, and a reason why nothing may be started after it
  , jobStopped :: Bool -> IO a          -- ^ what to say if it did not end by itself; whether it had started
  }

runBounded :: Int -> [(k, IO a)] -> (k -> IO ()) -> (k -> Either String a -> IO ()) -> IO [(k, Either String a)]
runBounded limit jobs = runExclusive limit [(k, Nothing :: Maybe (), Set.empty, job) | (k,job) <- jobs]

-- | For jobs that change nothing, so that there is nothing to say when they have to stop.
runExclusive
  :: Ord owner => Int -> [(k, Maybe owner, Set owner, IO a)]
  -> (k -> IO ()) -> (k -> Either String a -> IO ()) -> IO [(k, Either String a)]
runExclusive limit jobs onStart onFinish = do
  (results, reasons) <- runBatch limit
    [ Job key primary claims ((\value -> (Just value, Nothing)) <$> action) (const (return Nothing))
    | (key, primary, claims, action) <- jobs ]
    onStart (\key -> mapM_ (onFinish key) . sequence)
  case reasons of
    why : _ -> throwIO (LostChild why Nothing)
    [] -> return [(key, value) | (key, result) <- results, Just value <- [sequence result]]

-- | One coordinator owns the waiting list. No worker waits with a slot or
-- a partial claim. Keep siblings in order while skipping blocked work.
--
-- When a job gives a reason, no further one is started, the running ones are
-- stopped and waited for, and every job still has an outcome. Its claims are
-- never given to another job.
runBatch
  :: Ord owner => Int -> [Job k owner a]
  -> (k -> IO ()) -> (k -> Either String a -> IO ()) -> IO ([(k, Either String a)], [String])
runBatch limit jobs onStart onFinish = mask $ \restore -> do
  running <- newIORef []
  -- A job that has ended keeps its outcome, also when the batch is stopped at
  -- that moment.
  let run job = do
        answer <- restore (onStart (jobKey job) >> tryJob (jobWork job))
        onFinish (jobKey job) (fst <$> answer)
        return answer
      pump pending active busy results = do
        writeIORef running (map fst active)
        case if length active < max 1 limit then ready busy pending else Nothing of
          Just (item@(_,job),rest) -> do
            worker <- async (run job)
            pump rest ((worker,item):active) (Set.union (jobClaims job) busy) results
          Nothing | null active -> finished results []
          Nothing -> do
            _ <- restore (waitAnyCatch (map fst active))
            -- Several can have ended by now. All of them count before the next one is started.
            looked <- mapM (\entry -> (,) entry <$> poll (fst entry)) active
            let remaining = [entry | (entry,Nothing) <- looked]
            ended <- concat <$> sequence [settle outcome item | ((_,item),Just outcome) <- looked]
            case catMaybes [why | (_,why) <- ended] of
              [] -> pump pending remaining (Set.unions (map (jobClaims . snd . snd) remaining)) (map fst ended ++ results)
              reasons -> halt pending remaining (map fst ended ++ results) reasons
      halt pending active results reasons = do
        stop
        ended <- concat <$> mapM (\(worker,item) -> waitCatch worker >>= \outcome -> settle outcome item) active
        never <- mapM (described False) pending
        finished (map fst ended ++ never ++ results) (reasons ++ catMaybes [why | (_,why) <- ended])
      -- Any other failure of a worker is one of the whole batch.
      settle (Right answer) (ordinal,job) =
        return [((ordinal,(jobKey job,fst <$> answer)), either (const Nothing) snd answer)]
      settle (Left problem) item
        | Just (LostChild why _) <- fromException problem = (\outcome -> [(outcome,Just why)]) <$> described True item
        | Just (_ :: SomeAsyncException) <- fromException problem = (\outcome -> [(outcome,Nothing)]) <$> described True item
        | otherwise = throwIO problem
      described started (ordinal,job) = (\outcome -> (ordinal,(jobKey job,outcome))) <$> tryJob (jobStopped job started)
      finished results reasons = return (map snd (sortOn fst results), reasons)
      -- Stop admission before sending cancellation. A slow Git grace period
      -- must not keep another worker from receiving its cancellation.
      stop = uninterruptibleMask_ $ readIORef running >>= mapConcurrently_ cancel
  pump (zip [0 :: Int ..] jobs) [] Set.empty [] `onException` stop
  where
    ready busy = findJob Set.empty []
      where
        findJob _ _ [] = Nothing
        findJob blocked skipped (item@(_,job):rest)
          | maybe False (`Set.member` blocked) (jobPrimary job) || not (Set.disjoint (jobClaims job) busy) =
              findJob (maybe blocked (`Set.insert` blocked) (jobPrimary job)) (item:skipped) rest
          | otherwise = Just (item, reverse skipped ++ rest)
