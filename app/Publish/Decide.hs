{-# LANGUAGE OverloadedStrings #-}

-- | What Commit & Push does with a repository, decided from observed facts alone.
module Publish.Decide
  ( decide
  , openQuestions, commitChanges, untrackedParts
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import Publish.Model
import Publish.Parse

-- | The first condition that holds decides. A fact that could not be read refuses the repository at the point where
-- the decision needs it, and only there.
decide :: Inclusion -> Facts -> Decision
decide inclusion facts = either id id $ do
  place <- need factPlace
  case place of
    AtCandidate    -> Right ()
    Elsewhere root -> Left (Refused [NotItsOwnRepository root])

  unmerged <- need factUnmerged
  operations <- need factOperations
  let unsafe = [Unmerged unmerged | not (null unmerged)] ++ map Unfinished operations
  if null unsafe then Right () else Left (Refused unsafe)

  headState <- need factHead
  (branch, commit) <- case headState of
    Detached           -> Left (Skipped HeadIsDetached)
    Unborn _           -> Left (Skipped NoCommitYet)
    OnBranch ref oid   -> Right (ref, oid)

  upstream <- need factUpstream
  (tracking, theirs, remote, target) <- case upstream of
    NoUpstream           -> Left (Skipped HasNoUpstream)
    LocalUpstream ref    -> Left (Skipped (UpstreamIsLocal ref))
    GoneUpstream ref     -> Left (Skipped (UpstreamIsGone ref))
    RemoteUpstream r c n b -> Right (r, c, n, b)

  route <- need factRoute
  if routeRef route /= tracking || routeRemote route /= remote
    then Left (Skipped (PushGoesElsewhere tracking (routeRef route)))
    else Right ()
  if routeMirror route then Left (Skipped (RemoteIsMirror remote)) else Right ()

  addresses <- need factAddresses
  distance <- need factDistance
  if behindBy distance > 0 then Left (Skipped (IsBehind (behindBy distance))) else Right ()

  tracked <- need factChanges
  submodules <- need factSkippedSubmodules
  untracked <- need factUntracked
  let listed = [Change path Added FromUntracked | path <- untrackedFiles untracked]
      fileCount = length listed + length [() | LeftOut _ why <- untrackedKept untracked, why /= NestedRepository]
      (changes, leftOut) = case inclusion of
        TrackedOnly   -> (tracked, submodules)
        WithUntracked -> (sort (tracked ++ listed), submodules ++ untrackedKept untracked)
  Right $ if null changes && aheadBy distance == 0
    then NothingToDo fileCount leftOut
    else Publish Plan
      { planBranch         = branch
      , planHead           = commit
      , planUpstream       = tracking
      , planUpstreamCommit = theirs
      , planRemote         = remote
      , planRemoteBranch   = target
      , planFetchAddress   = fetchAddress addresses
      , planPushAddresses  = pushAddresses addresses
      , planChanges        = changes
      , planExisting       = aheadBy distance
      , planUntracked      = if inclusion == TrackedOnly then fileCount else 0
      , planLeftOut        = leftOut
      }
  where
    need :: (Facts -> Either Trouble a) -> Either Decision a
    need fact = either (Left . Refused . (: []) . Unreadable) Right (fact facts)

-- ---------------------------------------------------------------------------
-- What a commit of the tracked files would contain
--
-- The raw records compare HEAD with the working tree without refreshing the index, so they also name files whose
-- timestamp changed and nothing else. The line counts, taken from the content, leave those out. For binary files
-- they say nothing, so there the status (which does compare content) and, for what it lists, the object the file
-- would become decide.

-- | The paths whose content the line counts leave open. The caller finds out which object each would become.
openQuestions :: Status -> ([TreeChange], Map Path LineCount) -> [(Path, ByteString)]
openQuestions status (raw, counts) =
  [ (treePath change, oldObject change)
  | change <- raw
  , sameKindOfFile change
  , not (isLinkMode (newMode change))
  , Map.lookup (treePath change) counts == Just BinaryContent
  , Map.member (treePath change) (statusEntries status)
  ]

-- | The changes a commit of the tracked files makes, and the submodules it passes over.
commitChanges
  :: Set Path                            -- ^ open questions that turned out to have HEAD's content
  -> Set Path                            -- ^ submodules whose new commits Git is told to ignore
  -> Status
  -> ([TreeChange], Map Path LineCount)
  -> ([Change], [LeftOut])
commitChanges unchanged ignored status (raw, counts) = (sort changes, passedOver)
  where
    changes =
      [ Change (treePath change) kind InIndex
      | change <- raw, Just kind <- [kindBetween (oldMode change) (newMode change)], isReal change ]
      ++ [ Change path Modified InIndex | path <- stagedBack ]

    isReal change
      | isSubmoduleMode (newMode change) && isSubmoduleMode (oldMode change) =
          not (Set.member path ignored) || indexState path /= '.'
      | sameKindOfFile change = case Map.lookup path counts of
          Nothing            -> False
          Just Lines         -> True
          Just BinaryContent -> Map.member path (statusEntries status) && not (Set.member path unchanged)
      | otherwise = True
      where path = treePath change

    -- An ignored submodule that was staged and then set back to HEAD's commit: the staged state is committed.
    stagedBack =
      [ path | path <- Set.toList ignored, indexState path == 'M', path `notElem` map treePath raw ]

    passedOver =
      [ LeftOut path IgnoredSubmodule
      | path <- Set.toList ignored
      , Just entry <- [Map.lookup path (statusEntries status)]
      , inIndex entry == '.', inWorktree entry /= '.' ]

    indexState path = maybe '.' inIndex (Map.lookup path (statusEntries status))

-- | A regular file or link on both sides with the same mode: only its content can differ.
sameKindOfFile :: TreeChange -> Bool
sameKindOfFile change = oldMode change == newMode change && not (isSubmoduleMode (newMode change))

-- | The untracked files that can be added one by one, and those that cannot.
untrackedParts :: Status -> Untracked
untrackedParts status = Untracked
  { untrackedFiles = [path | (path, Nothing) <- judged]
  , untrackedKept  = [LeftOut path reason | (path, Just reason) <- judged]
  }
  where
    judged = [(path, obstacle path) | path <- statusUntracked status]
    entries = statusEntries status

    obstacle path
      | "/" `B.isSuffixOf` path                              = Just NestedRepository
      | maybe False ((== 'D') . inIndex) (Map.lookup path entries) = Just RemovedFromIndex
      | any trackedNow (parents path) || trackedBelow path   = Just BlockedByTrackedPath
      | otherwise                                            = Nothing

    trackedNow path = maybe False (C.any (/= '0') . indexMode) (Map.lookup path entries)
    trackedBelow path =
      any (trackedNow . fst) (takeWhile (B.isPrefixOf below . fst) (Map.toAscList (snd (Map.split below entries))))
      where below = path <> "/"
    parents path = [B.take cut path | cut <- C.elemIndices '/' path]
