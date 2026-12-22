{-# LANGUAGE OverloadedStrings #-}

-- | The Git command sequences the execution of a plan will use, run here by test code to learn what they leave
-- behind. Product code takes their place when it commits and pushes itself.
module Candidate (Ending(..), commitPlanned, undoPreparation, pushPlanned, commitHost) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Publish.Decide
import Publish.Git
import Publish.Model
import Publish.Parse

data Ending
  = NotPrepared Trouble             -- ^ the untracked files could not be added; nothing was changed
  | Committed CommitId
  | NotCommitted Trouble (Either Trouble ())   -- ^ and whether the preparation was undone
  | Unclear (Maybe CommitId)
  deriving (Eq, Show)

commitPlanned :: Git -> FilePath -> ByteString -> Plan -> IO Ending
commitPlanned how directory message plan = do
  prepared <- if null added then return Nothing else Just <$> gitWith how directory
    ["update-index", "--add", "-z", "--stdin"] (nul added)
  case prepared of
    Just result | not (succeeded result) -> return (NotPrepared (complaint result))
    _ -> do
      result <- git how directory ["commit", "-a", "-m", message]
      after <- git how directory ["rev-parse", "--verify", "--quiet", "HEAD^{commit}"]
      let now = if succeeded after then Just (C.strip (output after)) else Nothing
      case (succeeded result, now) of
        (True, Just commit) | commit /= planHead plan -> return (Committed commit)
        (_, Just commit) | commit == planHead plan    -> NotCommitted (complaint result) <$> undoPreparation how directory added
        _ -> return (Unclear now)
  where added = [changePath change | change <- planChanges plan, changeOrigin change == FromUntracked]

undoPreparation :: Git -> FilePath -> [Path] -> IO (Either Trouble ())
undoPreparation _ _ [] = return (Right ())
undoPreparation how directory added = do
  result <- gitWith how directory ["update-index", "--force-remove", "-z", "--stdin"] (nul added)
  return (if succeeded result then Right () else Left (complaint result))

nul :: [ByteString] -> ByteString
nul = B.concat . map (<> "\0")

pushPlanned :: Git -> FilePath -> Plan -> CommitId -> IO Result
pushPlanned how directory plan commit = do
  settings <- git how directory ["config", "-z", "--get-regexp", "^(push\\.recursesubmodules|submodule\\.recurse)$"]
  let off = [Just "no", Just "false", Just "off", Just "0", Just ""]
      check = case map snd (parseConfig (output settings)) of
        []     -> False
        values -> fmap (C.map lower) (last values) `notElem` off
      lower char = if char >= 'A' && char <= 'Z' then toEnum (fromEnum char + 32) else char
  git how directory
    [ "push", "--no-follow-tags", "--recurse-submodules=" <> (if check then "check" else "no"), "--"
    , planRemote plan, commit <> ":" <> planRemoteBranch plan ]

-- | A stand-in for the program that commits, to be killed or interrupted.
commitHost :: FilePath -> IO ()
commitHost directory = do
  opened <- openGit
  case opened of
    Left trouble -> C.putStrLn trouble
    Right how -> do
      decision <- decide WithUntracked <$> observe how directory
      case decision of
        Publish plan -> do
          C.putStrLn "committing"
          commitPlanned how directory "held" plan >>= print
        other -> print other
