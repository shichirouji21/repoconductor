{-# LANGUAGE OverloadedStrings #-}

-- | Carrying out a confirmed plan in one repository. This is the only place where Commit & Push changes anything.
module Publish.Run (publish) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (toLower)
import Publish.Decide
import Publish.Git
import Publish.Model
import Publish.Parse

-- | Looks at the repository again, and only if it is still as confirmed commits, checks the commit and pushes it.
-- Nothing is ever taken back but the files this function itself has put into the index.
publish :: Git -> Inclusion -> ByteString -> FilePath -> Plan -> IO Outcome
publish how inclusion message directory plan = do
  fresh <- decide inclusion <$> observe how directory
  case changedSince plan fresh of
    []
      | null (planChanges plan) -> push how directory plan Nothing
      | otherwise               -> commit how message directory plan
    differences -> return (ChangedSince differences)

commit :: Git -> ByteString -> FilePath -> Plan -> IO Outcome
commit how message directory plan = do
  prepared <- if null added then return Nothing else
    Just <$> gitWith how directory ["update-index", "--add", "-z", "--stdin"] (nulTerminated added)
  case prepared of
    Just result | not (succeeded result) -> return (NotCommitted (complaint result) [])  -- it adds all files or none
    _ -> do
      result <- git how directory ["commit", "-a", "-m", message]
      after <- commitAt how directory "HEAD"
      let headNow = either (const Nothing) Just after
      -- Only while HEAD is where it was: otherwise the files may be in a commit, and taking them out of the index
      -- would stage their deletion. Then the outcome names those that are staged.
      left <- case headNow of
        Just now | now == planHead plan -> takeBack
        _                               -> stillStaged
      case commitResult (succeeded result) (planHead plan) headNow of
        CommitCreated new   -> push how directory plan (Just new)
        CommitNotCreated    -> return (NotCommitted (complaint result) left)
        CommitContradicts _ -> return (CommitUnclear (succeeded result) headNow (complaint result) left)
  where
    added = [changePath change | change <- planChanges plan, changeOrigin change == FromUntracked]
    takeBack
      | null added = return []
      | otherwise = do
          result <- gitWith how directory ["update-index", "--force-remove", "-z", "--stdin"] (nulTerminated added)
          return (if succeeded result then [] else added)
    stillStaged
      | null added = return []
      | otherwise = do
          listing <- asking how directory
            ["diff-index", "--cached", "--raw", "-z", "--no-abbrev", "--no-renames", "--ignore-submodules=none", "HEAD", "--"]
          return $ case parseRawChanges =<< listing of
            Right changes -> filter (`elem` map treePath changes) added
            Left _        -> added                                     -- unknown, so none is left unmentioned

-- | Pushes the new commit, or else the confirmed HEAD, as the one thing that moves: one commit to one branch.
push :: Git -> FilePath -> Plan -> Maybe CommitId -> IO Outcome
push how directory plan new = do
  made <- traverse (inspect how directory (planHead plan)) new
  addresses <- readAddresses how directory (planRemote plan)
  submodules <- submodulePolicy how directory
  headTarget <- askingIfAny how directory ["symbolic-ref", "--quiet", "HEAD"]
  points <- commitAt how directory (planBranch plan)
  let now = BeforePush
        { checkedOut = (\ref -> if B.null ref then Nothing else Just (line ref)) <$> headTarget
        , branchCommit = points, addressesNow = pushAddresses <$> addresses }
      target = maybe (planHead plan) id new
  case obstacles plan target made now ++ either ((: []) . CannotCheck) (const []) submodules of
    [] -> do
      result <- git how directory
        [ "push", "--no-follow-tags", "--recurse-submodules=" <> either (const "check") id submodules, "--"
        , planRemote plan, target <> ":" <> planRemoteBranch plan ]
      if succeeded result
        then return (Published new (planExisting plan))
        else NotPushed new (PushFailed (complaint result)) <$> ahead
    found -> NotPushed new (HeldBack found) <$> ahead
  where
    ahead = do
      result <- git how directory ["rev-list", "--count", planUpstream plan <> ".." <> planBranch plan]
      return $ case C.readInt (output result) of
        Just (count, _) | succeeded result -> Just count
        _                                  -> Nothing

-- | The commit as it really is, compared with the HEAD it was meant to follow.
inspect :: Git -> FilePath -> CommitId -> CommitId -> IO NewCommit
inspect how directory before new = do
  parents <- asking how directory ["rev-list", "--parents", "--max-count=1", new]
  -- A submodule's own settings can hide its changes here, so none may be ignored.
  paths <- asking how directory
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
  fmap line <$> asking how directory ["rev-parse", "--verify", "--quiet", name <> "^{commit}"]

nulTerminated :: [ByteString] -> ByteString
nulTerminated = B.concat . map (<> "\0")
