module Types (RepoFilters(..), RepoMap, RepoStatus(..), JobState(..), jobLabel, ConductorOptions(..), defaultOptions, Notice(..)) where

import Data.Map (Map)
import Reading (Observation)

data JobState
  = JobIdle
  | JobPending
  | JobRunning
  | JobOk
  | JobWarn
  | JobErr String
  deriving (Eq, Show)

jobLabel :: JobState -> String
jobLabel JobIdle      = ""
jobLabel JobPending   = "wait"
jobLabel JobRunning   = "run"
jobLabel JobOk        = "ok"
jobLabel JobWarn      = "warn"
jobLabel (JobErr _)   = "err"

data RepoStatus = RepoStatus {
  statusObservation :: Observation,
  statusTags        :: [String],
  tagProblem        :: Maybe String,
  statusJob         :: JobState
} deriving (Eq, Show)

type RepoMap = Map FilePath RepoStatus

data RepoFilters = RepoFilters {
  filterDirty  :: Bool,
  filterName   :: String,
  filterBranch :: String,
  filterTag    :: String
} deriving (Eq, Show)

data ConductorOptions = ConductorOptions {
  optionPath             :: Maybe FilePath,
  optionRecurse          :: Bool,
  optionJobs             :: Maybe Int,
  optionStartupRefresh   :: Bool,
  optionDebug            :: Bool
} deriving (Eq, Show)

-- | Lines that stay on the dashboard until the next key.
data Notice = Notice {
  noticeLines    :: [String],
  noticeFreshKey :: Bool        -- ^ whether keys typed before it was shown are discarded
} deriving (Eq, Show)

defaultOptions :: ConductorOptions
defaultOptions = ConductorOptions {
  optionPath           = Nothing,
  optionRecurse        = True,
  optionJobs           = Nothing,
  optionStartupRefresh = True,
  optionDebug          = False
}

