{-# LANGUAGE ScopedTypeVariables #-}

module Concurrency (jobLimit, runBounded, runExclusive, tryJob) where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (async, cancel, mapConcurrently_, waitAny)
import Control.Exception (SomeAsyncException, SomeException, fromException, mask, onException, tryJust, uninterruptibleMask_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import qualified Data.Set as Set
import Data.Set (Set)

jobLimit :: IO Int
jobLimit = max 4 . (* 2) <$> getNumCapabilities

-- The exception text may include the command or its environment.
tryJob :: IO a -> IO (Either String a)
tryJob action = tryJust synchronous action
  where
    synchronous (problem :: SomeException) = case fromException problem :: Maybe SomeAsyncException of
      Just _  -> Nothing
      Nothing -> Just "Unexpected failure while running this job"

runBounded :: Int -> [(k, IO a)] -> (k -> IO ()) -> (k -> Either String a -> IO ()) -> IO [(k, Either String a)]
runBounded limit jobs = runExclusive limit [(k, Nothing :: Maybe (), Set.empty, job) | (k,job) <- jobs]

-- | One coordinator owns the waiting list. No worker waits with a slot or
-- a partial claim. Keep siblings in order while skipping blocked work.
runExclusive
  :: Ord owner => Int -> [(k, Maybe owner, Set owner, IO a)]
  -> (k -> IO ()) -> (k -> Either String a -> IO ()) -> IO [(k, Either String a)]
runExclusive limit jobs onStart onFinish = mask $ \restore -> do
  running <- newIORef []
  let run (key, _, _, action) = do
        onStart key
        answer <- tryJob action
        onFinish key answer
        return (key,answer)
      pump pending active busy results = do
        writeIORef running (map fst active)
        case if length active < max 1 limit then ready busy pending else Nothing of
          Just ((ordinal,job@(_,_,claims,_)),rest) -> do
            worker <- async (restore ((,) ordinal <$> run job))
            pump rest ((worker,claims):active) (Set.union claims busy) results
          Nothing | null active -> return (map snd (sortOn fst results))
          Nothing -> do
            (worker,answer) <- restore (waitAny (map fst active))
            let remaining = filter ((/= worker) . fst) active
            pump pending remaining (Set.unions (map snd remaining)) (answer:results)
      -- Stop admission before sending cancellation. A slow Git grace period
      -- must not keep another worker from receiving its cancellation.
      stop = uninterruptibleMask_ $ readIORef running >>= mapConcurrently_ cancel
  pump (zip [0 :: Int ..] jobs) [] Set.empty [] `onException` stop
  where
    ready busy = findJob Set.empty []
      where
        findJob _ _ [] = Nothing
        findJob blocked skipped (item@(_,(_,primary,claims,_)):rest)
          | maybe False (`Set.member` blocked) primary || not (Set.disjoint claims busy) =
              findJob (maybe blocked (`Set.insert` blocked) primary) (item:skipped) rest
          | otherwise = Just (item, reverse skipped ++ rest)
