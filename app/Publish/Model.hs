-- | The values Commit & Push works with: what was observed in a repository and what will be done about it.
--
-- Everything that comes from Git stays the exact bytes Git printed. Text for people is made in "Publish.Text".
module Publish.Model
  ( Path, Ref, CommitId, Address, Trouble
  , Inclusion(..)
  , ChangeKind(..), Origin(..), Change(..)
  , Operation(..), InProgress(..)
  , Place(..), Head(..), Upstream(..), Route(..), Addresses(..), Distance(..)
  , LeftOutReason(..), LeftOut(..), Untracked(..)
  , Facts(..)
  , Reason(..), Decision(..), Plan(..), planAddresses
  , Difference(..), CommitResult(..), Obstacle(..), NewCommit(..), BeforePush(..)
  , PushFailure(..), Outcome(..), StagedPaths(..), stagingCandidates
  ) where

import Data.ByteString (ByteString)

-- | A path relative to the top of its repository, with @/@ between its parts.
type Path = ByteString

-- | A full reference name such as @refs/heads/main@.
type Ref = ByteString

type CommitId = ByteString

-- | A push or fetch address as Git reports it after its own rewrites. It may contain a password.
type Address = ByteString

-- | Why something could not be read.
type Trouble = ByteString

-- | Which files a commit takes in besides the tracked ones.
data Inclusion = TrackedOnly | WithUntracked
  deriving (Eq, Show)

data ChangeKind = Added | Modified | Deleted | TypeChanged
  deriving (Eq, Ord, Show)

-- | Whether the path is in the index already or would be added to it for this commit.
data Origin = InIndex | FromUntracked
  deriving (Eq, Ord, Show)

-- | One path the new commit would change compared with HEAD.
data Change = Change
  { changePath   :: Path
  , changeKind   :: ChangeKind
  , changeOrigin :: Origin
  } deriving (Eq, Ord, Show)

data Operation = Merge | CherryPick | Revert | Rebase | ApplyPatches | RebaseOrApplyPatches | Sequence | Bisect
  deriving (Eq, Ord, Show)

-- | An unfinished Git operation and the name of the marker that shows it.
data InProgress = InProgress Operation ByteString
  deriving (Eq, Ord, Show)

-- | Where the repository that Git finds from a candidate directory is rooted.
data Place = AtCandidate | Elsewhere ByteString
  deriving (Eq, Show)

data Head = Detached | Unborn Ref | OnBranch Ref CommitId
  deriving (Eq, Show)

data Upstream
  = NoUpstream
  | LocalUpstream Ref
  | GoneUpstream Ref
  | RemoteUpstream
      { trackingRef    :: Ref          -- ^ the local view of the upstream branch
      , upstreamCommit :: CommitId     -- ^ the commit it points at, as last fetched
      , remoteName     :: ByteString
      , remoteBranch   :: Ref          -- ^ the branch's name on the remote
      }
  deriving (Eq, Show)

-- | Git's own push destination for the branch.
data Route = Route
  { routeRef    :: Ref                 -- ^ empty when Git has none
  , routeRemote :: ByteString
  , routeMirror :: Bool
  } deriving (Eq, Show)

data Addresses = Addresses
  { fetchAddress  :: Address
  , pushAddresses :: [Address]
  } deriving (Eq, Show)

data Distance = Distance
  { aheadBy  :: Int
  , behindBy :: Int
  } deriving (Eq, Show)

data LeftOutReason
  = NestedRepository        -- ^ an untracked directory that is a Git repository
  | RemovedFromIndex        -- ^ still on disk, but its removal from the index is staged
  | BlockedByTrackedPath    -- ^ a tracked path that is gone from disk needs the same name
  | IgnoredSubmodule        -- ^ new submodule commits that Git's configuration tells it to ignore
  deriving (Eq, Ord, Show)

-- | A path that exists or differs and that a commit with untracked files would still not take in.
data LeftOut = LeftOut Path LeftOutReason
  deriving (Eq, Ord, Show)

data Untracked = Untracked
  { untrackedFiles :: [Path]
  , untrackedKept  :: [LeftOut]
  } deriving (Eq, Show)

-- | What was observed in one repository. Each part says for itself when it could not be read, so that the decision
-- can tell a missing fact it needs from one it does not.
data Facts = Facts
  { factPlace      :: Either Trouble Place
  , factOperations :: Either Trouble [InProgress]
  , factUnmerged   :: Either Trouble [Path]
  , factHead       :: Either Trouble Head
  , factUpstream   :: Either Trouble Upstream
  , factRoute      :: Either Trouble Route
  , factAddresses  :: Either Trouble Addresses
  , factDistance   :: Either Trouble Distance
  , factChanges    :: Either Trouble [Change]      -- ^ what a commit of the tracked files would change
  , factSkippedSubmodules :: Either Trouble [LeftOut]
  , factUntracked  :: Either Trouble Untracked
  } deriving (Eq, Show)

-- | Why RepoConductor does not publish a repository.
data Reason
  = Unreadable Trouble
  | NotItsOwnRepository ByteString
  | Unmerged [Path]
  | Unfinished InProgress
  | HeadIsDetached
  | NoCommitYet
  | HasNoUpstream
  | UpstreamIsLocal Ref
  | UpstreamIsGone Ref
  | PushGoesElsewhere Ref Ref       -- ^ the upstream, and Git's own push destination (empty when there is none)
  | RemoteIsMirror ByteString
  | IsBehind Int
  deriving (Eq, Show)

data Decision
  = Refused [Reason]                -- ^ unsafe or unreadable
  | Skipped Reason                  -- ^ nothing is wrong, but there is no place to publish to
  | NothingToDo Int [LeftOut]       -- ^ in sync; the number of untracked files
  | Publish Plan
  deriving (Eq, Show)

-- | What will be done in one repository, and the state it was decided on.
data Plan = Plan
  { planBranch         :: Ref
  , planHead           :: CommitId
  , planUpstream       :: Ref
  , planUpstreamCommit :: CommitId
  , planRemote         :: ByteString
  , planRemoteBranch   :: Ref
  , planFetchAddress   :: Address
  , planPushAddresses  :: [Address]
  , planChanges        :: [Change]  -- ^ the paths of the new commit; none means that no commit is made
  , planExisting       :: Int       -- ^ local commits that are published with it
  , planUntracked      :: Int       -- ^ untracked files that exist and are not included
  , planLeftOut        :: [LeftOut]
  } deriving (Eq, Show)

planAddresses :: Plan -> [Address]
planAddresses plan = planFetchAddress plan : planPushAddresses plan

-- | How a repository differs from what was confirmed for it.
data Difference
  = NowDecided Decision             -- ^ it would no longer be published at all
  | NowOnBranch Ref
  | HeadNowAt CommitId
  | UpstreamNow Ref
  | UpstreamNowAt CommitId
  | PushesNowTo [Address]
  | ExistingNow Int
  | PathsNow [Change] [Change]      -- ^ appeared since, gone since
  | LeftOutNow [LeftOut]
  deriving (Eq, Show)

-- | What a commit command did, judged by its status and by HEAD together.
data CommitResult
  = CommitCreated CommitId
  | CommitNotCreated                -- ^ it failed and HEAD is where it was
  | CommitContradicts (Maybe CommitId)
      -- ^ it failed and HEAD is elsewhere, or it succeeded and HEAD is where it was; HEAD now, if it can be read
  deriving (Eq, Show)

-- | The commit RepoConductor made, as it is.
data NewCommit = NewCommit
  { commitParents :: Either Trouble [CommitId]
  , commitPaths   :: Either Trouble [(Change, Bool)]   -- ^ and whether the path is a submodule now
  } deriving (Eq, Show)

-- | The state when a push is about to start.
data BeforePush = BeforePush
  { checkedOut      :: Either Trouble (Maybe Ref)
  , branchCommit    :: Either Trouble CommitId
  , addressesNow    :: Either Trouble [Address]
  } deriving (Eq, Show)

-- | Why a commit is not pushed although the push was confirmed.
data Obstacle
  = OtherBranchCheckedOut (Maybe Ref)
  | BranchPointsElsewhere CommitId
  | OtherParents [CommitId]
  | UnconfirmedPaths [Change]
  | OtherAddresses [Address]
  | CannotCheck Trouble
  deriving (Eq, Show)

data PushFailure
  = HeldBack [Obstacle]             -- ^ the check before the push failed; Git was not asked to push
  | PushFailed Trouble
  deriving (Eq, Show)

-- | What happened to one repository.
data StagedPaths = Staged [Path] | PossiblyStaged [Path] Trouble
  deriving (Eq, Show)

stagingCandidates :: StagedPaths -> [Path]
stagingCandidates (Staged paths) = paths
stagingCandidates (PossiblyStaged paths _) = paths

data Outcome
  = AsPreviewed Decision            -- ^ nothing to do, skipped or refused, as the preview said
  | ChangedSince [Difference]       -- ^ refused when its turn came
  | NotStarted Trouble              -- ^ refused or failed before anything was changed
  | Published (Maybe CommitId) Int  -- ^ the new commit, if any, and the number of existing ones
  | NotCommitted Trouble [Path]     -- ^ why, and which added files Git would not take out of the index again
  | IndexFailed (Maybe Outcome) Trouble StagedPaths
      -- ^ an index command that failed after it had read its whole input; before the commit, or after this outcome
  | IndexUncertain (Maybe Outcome) Trouble [Path]
  | UncertainCommit Trouble [Path] -- ^ No reliable exit evidence and no verified HEAD
  | CommitUnclear Bool (Maybe CommitId) Trouble StagedPaths
      -- ^ whether the command reported success, HEAD afterwards, what Git said, and the added files that are still
      -- staged, or may be
  | NotPushed (Maybe CommitId) PushFailure (Either Trouble Int)
      -- ^ the new commit, if any; why; how far the branch is ahead now, if that can be read
  | IncompleteIndexInput (Maybe Outcome) Trouble StagedPaths
      -- ^ any preceding commit result, feed failure and the observed or possible index effects
  | Broken Trouble                  -- ^ RepoConductor itself failed
  deriving (Eq, Show)
