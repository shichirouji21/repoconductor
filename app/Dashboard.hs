-- | Dashboard intent and the results retained when work settles.
module Dashboard
  ( Choice(..), RepoAction(..), TagEdit(..), ActionSelection(..)
  , actionSelection, manualChoice, startupChoice, refreshTargets, actionName, switchArguments
  , Report(..), Cause(..), CauseSource(..), Importance(..), operationCause, labelCause
  , rankCauses, Recent(..), Results, emptyResults, recordActions, recordStatus
  , reports, failedAt, publicationResult, commandReport
  ) where

import Capture (Captured(..), CommandResult(..), Stream(..), StreamEnd(..))
import qualified Data.ByteString as B
import Data.Char (isAlphaNum, isHexDigit, isSpace, toLower)
import Data.List (isPrefixOf, partition, sortOn)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Ord (Down(..))
import qualified Data.Set as Set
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

data CauseSource = StdoutCause | StderrCause | OperationCause
  deriving (Eq, Ord, Show)

data Importance = OperationFact | Salient | DiagnosticForm | FinalLine | InitialLine | InteriorLine | OpaqueLine
  deriving (Eq, Ord, Show)

data Cause = Cause
  { causeSource :: CauseSource
  , importance :: Importance
  , causeText :: String
  } deriving (Eq, Show)

operationCause :: String -> Cause
operationCause = Cause OperationCause OperationFact

labelCause :: Cause -> String
labelCause (Cause source _ message) = case source of
  StdoutCause -> "stdout | " ++ message
  StderrCause -> "stderr | " ++ message
  OperationCause -> message

-- | Rank distinct retained evidence for the compact view. A command/path
-- diagnostic and explicit causes outrank ordinary prose. Among other lines,
-- prefer distinct readable content over repetition or mere line length.
rankCauses :: [Cause] -> [Cause]
rankCauses = sortOn priority . Map.elems . Map.fromListWith stronger
  . map (\cause -> ((causeSource cause, causeText cause), cause))
  where
    stronger one other = if priority one < priority other then one else other
    priority cause =
      let text = causeText cause
          strength = case importance cause of
            OperationFact -> 0 :: Int
            Salient | "conflict" `isPrefixOf` map toLower text -> 1
            Salient -> 2
            DiagnosticForm -> 3
            _ -> 4
          readable = evidenceText text
          diversity = Set.size (Set.fromList (map toLower (filter isAlphaNum readable)))
          escaped = null readable
      in (strength, escaped, Down diversity, importance cause)

-- Ignore encoded control prefixes for ranking, never for retained output.
-- An escaped color or bad byte does not make the message after it opaque.
evidenceText :: String -> String
evidenceText text = case dropWhile isSpace text of
  '\\' : 'x' : '1' : 'b' : '[' : more ->
    evidenceText (drop 1 (dropWhile (\c -> c < '@' || c > '~') more))
  '\\' : 'x' : a : b : more | isHexDigit a && isHexDigit b -> evidenceText more
  '\\' : 'u' : '{' : more | (digits, '}' : rest) <- span isHexDigit more, not (null digits) ->
    evidenceText rest
  '\\' : 't' : more -> evidenceText more
  remaining -> remaining

data Report = Report
  { operation :: String
  , failed :: Bool
  , summary :: [String]
  , detail :: [String]
  , explanations :: [Cause]
  , outcomeFacts :: [String]
  , captureWarnings :: [String]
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
  LaunchFailed message ->
    let cause = "Could not start: " ++ unwords (showText charset (pathBytes message))
    in Report label True [cause] [] [operationCause cause] [] []
  Exited code output -> Report label problem
    (exit ++ outBrief ++ errBrief) (exit ++ outFull ++ errFull) explanationsForCommand facts (outNotes ++ errNotes)
    where
      problem = code /= ExitSuccess || any ((/= Complete) . streamEnd) [capturedOut output, capturedErr output]
      exit = ["Exited successfully" | code == ExitSuccess && problem] ++ statusText code
      format source stream =
        let (causes, retained) = renderStream charset source stream
            issue = streamIssue charset (streamEnd stream)
            notes = map (labelCause . Cause source OperationFact)
              (["output truncated" | streamTruncated stream] ++ catMaybes [issue])
            brief = map labelCause (take 1 (rankCauses causes)) ++ notes
        in (causes, Cause source OperationFact <$> issue, brief, retained ++ notes, notes)
      (outCauses, outIssue, outBrief, outFull, outNotes) = format StdoutCause (capturedOut output)
      (errCauses, errIssue, errBrief, errFull, errNotes) = format StderrCause (capturedErr output)
      candidates = outCauses ++ errCauses
      issues = catMaybes [outIssue, errIssue]
      explanationsForCommand
        | code == ExitSuccess && not (null issues) = issues ++ candidates
        | null candidates = issues ++ map operationCause exit
        | otherwise = candidates
      facts = filter (\text -> operationCause text `notElem` explanationsForCommand) exit
  where
    statusText ExitSuccess = []
    statusText (ExitFailure code)
      | code < 0 = ["Terminated by signal " ++ show (negate code)]
      | otherwise = ["Exited with status " ++ show code]

renderStream :: Charset -> CauseSource -> Stream -> ([Cause], [String])
renderStream charset source output =
  (map (\text -> Cause source (importanceOf text) text) (nonempty (rendered ++ samples)), retained)
  where
    pieces = streamPieces output
    rendered = concatMap (showText charset) pieces
    selected = Set.fromList (filter specific (concatMap (showText charset) (streamImportant output)))
    nonempty = filter (not . all isSpace)
    specific text = text /= "fatal: Could not read from remote repository."
    readable = not . null . evidenceText
    candidates = case nonempty (filter readable rendered) of
      [] -> nonempty rendered
      text -> text
    beginning = case candidates of first : _ -> Just first; [] -> Nothing
    ending = List.foldl' (\_ text -> Just text) Nothing candidates
    importanceOf text
      | Set.member text selected = Salient
      | isDiagnostic (evidenceText text) = DiagnosticForm
      | not (readable text) = OpaqueLine
      | Just text == ending = FinalLine
      | Just text == beginning = InitialLine
      | otherwise = InteriorLine
    isDiagnostic text = case break (== ':') text of
      (program, ':' : ' ' : remaining) | not (null program) -> case break (== ':') remaining of
        (context, ':' : ' ' : message) -> not (null context || null message)
        _ -> False
      _ -> False
    line = labelCause . Cause source OperationFact
    render = map line . showText charset
    retained = case pieces of
      [front, back] | streamTruncated output ->
        render front ++ [line "output omitted between retained portions"] ++ extra ++ render back
      _ -> concatMap render pieces
    extraPieces = [candidate | candidate <- streamImportant output, not (any (B.isInfixOf candidate) pieces)]
    samples = concatMap (showText charset) extraPieces
    extra = concatMap render extraPieces

streamIssue :: Charset -> StreamEnd -> Maybe String
streamIssue charset ending = case ending of
  Complete -> Nothing
  PipeStillOpen -> Just "capture incomplete: pipe still open after exit"
  ReadFailed why -> Just ("capture incomplete: " ++ unwords (showText charset (pathBytes why)))
