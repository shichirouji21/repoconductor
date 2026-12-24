-- | Dashboard intent and the results retained when work settles.
module Dashboard
  ( Choice(..), RepoAction(..), TagEdit(..), ActionSelection(..)
  , actionSelection, manualChoice, startupChoice, refreshTargets, actionName, switchArguments
  , Report(..), Recent(..), Results, emptyResults, recordActions, recordStatus
  , reports, failedAt, publicationResult, commandReport
  ) where

import Capture (Captured(..), CommandResult(..), Stream(..), StreamEnd(..))
import qualified Data.ByteString as B
import Data.Char (isSpace)
import Data.List (find, isPrefixOf, partition)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Publish.Model (Outcome(..))
import Publish.Text (Charset, pathBytes, showText)
import System.Exit (ExitCode(..))

data RepoAction = Fetch | Pull | Switch String | Lazygit | Manual String
  deriving (Eq, Show)

data TagEdit = AddTag String | RemoveTag String | ClearTags
  deriving (Eq, Show)

data Choice = NoWork | Update | Run RepoAction | EditTags TagEdit | CommitAndPush
  deriving (Eq, Show)

data ActionSelection = Chosen Choice | EnterBranch | EnterManual
  deriving (Eq, Show)

actionSelection :: Char -> ActionSelection
actionSelection key = case key of
  'f' -> Chosen (Run Fetch)
  'p' -> Chosen (Run Pull)
  's' -> EnterBranch
  'c' -> Chosen CommitAndPush
  'l' -> Chosen (Run Lazygit)
  'm' -> EnterManual
  _ -> Chosen NoWork

manualChoice :: String -> Choice
manualChoice "" = NoWork
manualChoice command = Run (Manual command)

startupChoice :: Bool -> Choice
startupChoice enabled = if enabled then Update else NoWork

-- | The selection is frozen before work. The separate confirmation result
-- supplies preview candidates only when the publish operation was confirmed.
refreshTargets :: Choice -> [FilePath] -> Maybe [FilePath] -> [FilePath]
refreshTargets choice selection confirmed = case choice of
  Update -> selection
  Run _ -> selection
  CommitAndPush -> maybe [] id confirmed
  _ -> []

actionName :: RepoAction -> String
actionName action = case action of
  Fetch -> "Fetch"
  Pull -> "Pull"
  Switch _ -> "Switch"
  Lazygit -> "lazygit"
  Manual _ -> "Manual"

switchArguments :: String -> [String]
switchArguments branch = ["switch", "--", branch]

data Report = Report
  { operation :: String
  , failed :: Bool
  , summary :: [String]
  , detail :: [String]
  } deriving (Eq, Show)

data Recent = Recent
  { earlier :: Bool
  , latestReport :: Report
  } deriving (Eq, Show)

data Results = Results
  { actions :: Map FilePath Recent
  , statuses :: Map FilePath Recent
  } deriving (Eq, Show)

emptyResults :: Results
emptyResults = Results Map.empty Map.empty

-- | A selected candidate with no attempt keeps its last failure as an earlier result.
recordActions :: Map FilePath (Maybe Report) -> Results -> Results
recordActions outcomes results
  | Map.null outcomes = results
  | otherwise = results { actions = Map.union observed (markEarlier (actions results)) }
  where observed = Map.mapMaybe (fmap (Recent False)) outcomes

-- | Successful status clears that path's status error independently of actions.
recordStatus :: Map FilePath (Maybe Report) -> Results -> Results
recordStatus outcomes results
  | Map.null outcomes = results
  | otherwise = results { statuses = Map.union failures (markEarlier remaining) }
  where
    failures = Map.mapMaybe (fmap (Recent False)) outcomes
    remaining = Map.difference (statuses results) outcomes

markEarlier :: Map FilePath Recent -> Map FilePath Recent
markEarlier = Map.map (\report -> report { earlier = True })

reports :: Results -> [(FilePath, Recent)]
reports results = failures ++ successes
  where
    allResults =
      filter (\(_, entry) -> not (earlier entry) || failed (latestReport entry)) (Map.toAscList (actions results))
        ++ Map.toAscList (statuses results)
    (failures, successes) = partition (failed . latestReport . snd) allResults

failedAt :: FilePath -> Results -> Bool
failedAt path results =
  any (maybe False (failed . latestReport) . Map.lookup path) [actions results, statuses results]

publicationResult :: Outcome -> Maybe Bool
publicationResult outcome = case outcome of
  AsPreviewed _ -> Nothing
  Published _ _ -> Just True
  _ -> Just False

commandReport :: Charset -> String -> CommandResult -> Report
commandReport charset label resultOfCommand = case resultOfCommand of
  LaunchFailed message -> Report label True
    ["Could not start: " ++ unwords (showText charset (pathBytes message))] []
  Exited code output -> Report label problem
    (exit ++ outBrief ++ errBrief) (exit ++ outDetail ++ errDetail)
    where
      problem = code /= ExitSuccess || any ((/= Complete) . streamEnd) [capturedOut output, capturedErr output]
      exit = ["Exited successfully" | code == ExitSuccess && problem] ++ statusText code
      (outBrief, outDetail) = renderStream charset problem "stdout" (capturedOut output)
      (errBrief, errDetail) = renderStream charset problem "stderr" (capturedErr output)
  where
    statusText ExitSuccess = []
    statusText (ExitFailure code)
      | code < 0 = ["Terminated by signal " ++ show (negate code)]
      | otherwise = ["Exited with status " ++ show code]

renderStream :: Charset -> Bool -> String -> Stream -> ([String], [String])
renderStream charset problem label output =
  (map line (catMaybes [chosen] ++ notices), retained ++ map line notices)
  where
    pieces = streamPieces output
    rendered = concatMap (showText charset) pieces
    selected = concatMap (showText charset) (streamImportant output)
    nonempty = find (not . all isSpace)
    specific text = text /= "fatal: Could not read from remote repository."
    readable text = not (any (`isPrefixOf` dropWhile isSpace text) ["\\x", "\\u{"])

    chosen = if problem
      then nonempty (reverse (filter specific selected) ++ reverse selected
        ++ filter readable (reverse rendered) ++ reverse rendered)
      else nonempty rendered
    line text = label ++ " | " ++ text
    render = map line . showText charset
    retained = case pieces of
      [front, back] | streamTruncated output ->
        render front ++ [line "output omitted between retained portions"] ++ extra ++ render back
      _ -> concatMap render pieces
    extra = concatMap render
      [candidate | candidate <- streamImportant output, not (any (B.isInfixOf candidate) pieces)]
    notices = ["output truncated" | streamTruncated output] ++ case streamEnd output of
      Complete -> []
      PipeStillOpen -> ["capture incomplete: pipe still open after exit"]
      ReadFailed why -> ["capture incomplete: " ++ unwords (showText charset (pathBytes why))]
