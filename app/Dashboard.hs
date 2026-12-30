-- | Dashboard intent and the results retained when work settles.
module Dashboard
  ( Choice(..), RepoAction(..), TagEdit(..), ActionSelection(..)
  , actionSelection, manualChoice, startupChoice, refreshTargets, actionName, switchArguments
  , Report(..), ReportResult(..), failed, Cause(..), CauseSource(..), Importance(..), operationCause, labelCause
  , rankCauses, Recent(..), Results, emptyResults, recordActions, recordStatus
  , reports, resultAt, publicationResult, commandReport
  ) where

import Capture (Captured(..), CommandResult(..), LineSample(..), Stream(..), StreamEnd(..),
                streamDisplayPieces, streamExtraSamples, streamKnownLines)
import Data.Char (isAlphaNum, isDigit, isSpace, toLower)
import Data.List (mapAccumL, partition, sortOn)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.Ord (Down(..))
import DiagnosticEvidence (SamplePriority(ConflictSample, GitSample), diagnosticCue, diagnosticFields, evidenceText, samplePriority)
import qualified Data.Set as Set
import Publish.Model (Outcome(..))
import Publish.Text (Charset, pathBytes, showText)
import System.Exit (ExitCode(..))

data RepoAction = Fetch | Pull | Switch String | Lazygit | Manual String
  deriving (Eq, Show)

data TagEdit = AddTag String | RemoveTag String | ClearTags
  deriving (Eq, Show)

data Choice = NoWork | Update | Run RepoAction | EditTags TagEdit | ReviewTags | CommitAndPush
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

-- | Update measures everything that the scan found, whatever the filters show: a repository that a filter hides can only
-- appear with a later change once it is measured again. An action is followed by its own selection, frozen before the work. The separate confirmation
-- result supplies preview candidates only when the publish operation was confirmed.
refreshTargets :: Choice -> [FilePath] -> [FilePath] -> Maybe [FilePath] -> [FilePath]
refreshTargets choice scanned selection confirmed = case choice of
  Update -> scanned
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

data Importance = OperationFact | ConflictDiagnostic | Salient | FactoredDiagnostic | DiagnosticForm | FinalLine | InitialLine | InteriorLine | RepeatedLine | OpaqueLine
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

data EvidenceFamily
  = FormattedFamily CauseSource String String
  | PlainFamily CauseSource String
  deriving (Eq, Ord)

-- | Repeated envelopes are not repeated payloads. Keep distinct evidence
-- eligible and show a common formatted context once in a compact preview.
-- Full output and Details retain the original lines.
rankCauses :: [Cause] -> [Cause]
rankCauses causes = [cause | (cause, _, _, _) <- strong] ++ snd (mapAccumL factor Set.empty representatives)
  where
    indexed = zip [0 :: Int ..] causes
    observed = [(cause, n, family, content) | (n, cause) <- indexed,
                  let (family, content) = evidenceFamily cause]
    families = Map.fromListWith (+) [(family, 1 :: Int) | (_, _, family, _) <- observed]
    descriptions = Map.fromListWith (+)
      [((family, payloadKey content), 1 :: Int) | (_, _, family, content) <- observed]
    distinct = Map.fromListWith stronger
      [((causeSource cause, causeText cause), item) | item@(cause, _, _, _) <- observed]
    (strong, ordinary) = partition (\(cause, _, _, _) -> importance cause <= Salient)
      (sortOn priority (Map.elems distinct))
    (_, leaders) = List.foldl' group (Set.empty, []) ordinary
    representatives = reverse leaders
    group (seen, first) item@(_, _, family, content)
      | Set.member key seen = (seen, first)
      | otherwise = (Set.insert key seen, item : first)
      where key = (family, payloadKey content)
    payloadKey (context, message) = (withoutCounters <$> context, message)
    descriptionCount family content = Map.findWithDefault 0 (family, payloadKey content) descriptions
    contexts = Map.fromListWith (++)
      [(family, [context]) | (_, _, family, (Just context, _)) <- representatives]
    common = Map.mapMaybe sharedContext contexts
    sharedContext (one : two : more) =
      Just (List.foldl' commonPrefix one (two : more))
    sharedContext _ = Nothing
    commonPrefix one two = map fst (takeWhile (uncurry (==)) (zip one two))
    factor seen (cause, _, family@(FormattedFamily _ program _), content@(Just context, message)) =
      case Map.lookup family common of
        Just shared ->
          let contextPart = if Set.member family seen then drop (length shared) context else program ++ " " ++ context
              display = message ++ if null contextPart then "" else " (" ++ contextPart ++ ")"
          in (Set.insert family seen, markRepeat family content (cause { importance = FactoredDiagnostic, causeText = display }))
        Nothing -> (seen, markRepeat family content cause)
    factor seen (cause, _, family, content) = (seen, markRepeat family content cause)
    markRepeat family content cause
      | descriptionCount family content > 1 && not (diagnosticCue content) = cause { importance = RepeatedLine }
      | otherwise = cause
    stronger one other = if priority one < priority other then one else other
    priority (cause, n, family, content) =
      let text = causeText cause
          strength = case importance cause of
            OperationFact -> 0 :: Int
            ConflictDiagnostic -> 1
            Salient -> 2
            OpaqueLine -> 5
            _ | diagnosticCue content -> 3
            _ -> 4
          readable = evidenceText text
          diversity = Set.size (Set.fromList (map toLower (filter isAlphaNum readable)))
          duplicates = descriptionCount family content > 1
          recurring = Map.findWithDefault 0 family families > 1
      in (strength, null readable, duplicates, recurring, Down (if recurring then n else 0),
            importance cause > DiagnosticForm, Down diversity, importance cause)
    evidenceFamily cause =
      let text = evidenceText (causeText cause)
          source = causeSource cause
      in case diagnosticFields text of
           Just (program, context, message) ->
             let topic = maybe context id (listToMaybe (words context))
             in (FormattedFamily source program (withoutCounters topic), (Just context, message))
           Nothing -> (PlainFamily source (withoutCounters text), (Nothing, text))
    withoutCounters [] = []
    withoutCounters (char : more)
      | isDigit char = '#' : withoutCounters (dropWhile isDigit more)
      | otherwise = char : withoutCounters more

data ReportResult = Succeeded | SucceededWithWarning | Failed
  deriving (Eq, Ord, Show)

data Report = Report
  { operation :: String
  , resultState :: ReportResult
  , summary :: [String]
  , detail :: [String]
  , explanations :: [Cause]
  , outcomeFacts :: [String]
  , captureWarnings :: [String]
  } deriving (Eq, Show)

failed :: Report -> Bool
failed = (== Failed) . resultState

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
      filter (\(_, entry) -> not (earlier entry) || resultState (latestReport entry) /= Succeeded) (Map.toAscList (actions results))
        ++ Map.toAscList (statuses results)
    (failures, successes) = partition (failed . latestReport . snd) allResults

resultAt :: FilePath -> Results -> ReportResult
resultAt path results = max (at (actions results)) (at (statuses results))
  where at = maybe Succeeded (resultState . latestReport) . Map.lookup path

publicationResult :: Outcome -> Maybe Bool
publicationResult outcome = case outcome of
  AsPreviewed _ -> Nothing
  Published _ _ -> Just True
  _ -> Just False

commandReport :: Charset -> String -> CommandResult -> Report
commandReport charset label resultOfCommand = case resultOfCommand of
  LaunchFailed message -> notStarted message
  NoProgram message -> notStarted message
  Exited code output -> Report label result
    (exit ++ outBrief ++ errBrief) (exit ++ outFull ++ errFull) explanationsForCommand facts (outNotes ++ errNotes)
    where
      result
        | code /= ExitSuccess = Failed
        | any ((/= Complete) . streamEnd) [capturedOut output, capturedErr output] = SucceededWithWarning
        | otherwise = Succeeded
      exit = ["Exited successfully (capture incomplete)" | result == SucceededWithWarning] ++ statusText code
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
        | result == SucceededWithWarning = operationCause "Succeeded (capture incomplete)" : candidates
        | null candidates = issues ++ map operationCause exit
        | otherwise = candidates
      facts = [text | result /= SucceededWithWarning, text <- exit
                    , operationCause text `notElem` explanationsForCommand]
  where
    notStarted message =
      let cause = "Could not start: " ++ unwords (showText charset (pathBytes message))
      in Report label Failed [cause] [] [operationCause cause] [] []
    statusText ExitSuccess = []
    statusText (ExitFailure code)
      | code < 0 = ["Terminated by signal " ++ show (negate code)]
      | otherwise = ["Exited with status " ++ show code]

renderStream :: Charset -> CauseSource -> Stream -> ([Cause], [String])
renderStream charset source output = (candidates, retained)
  where
    pieces = streamDisplayPieces output
    linesWithEvidence = [(stored, text) | stored <- streamKnownLines output, text <- showText charset (sampleText stored), not (all isSpace text)]
    candidates = case linesWithEvidence of
      [] -> [Cause source OpaqueLine ("retained fragment: " ++ text) | text <- take 1 fragments]
      entries -> [Cause source (importanceOf stored text) text | (stored, text) <- entries]
    fragments = [text | piece <- reverse pieces, text <- reverse (showText charset piece), not (all isSpace text)]
    readable = not . null . evidenceText
    readableLines = filter (readable . snd) linesWithEvidence
    beginning = case readableLines of first : _ -> Just (sampleOffset (fst first)); [] -> Nothing
    ending = List.foldl' (\_ (stored, _) -> Just (sampleOffset stored)) Nothing readableLines
    evidence stored text
      | sampleHasGap stored || not (sampleTerminated stored) && streamEnd output /= Complete = sampleEvidence stored
      | otherwise = samplePriority text
    importanceOf stored text
      | Just ConflictSample <- evidence stored text = ConflictDiagnostic
      | Just GitSample <- evidence stored text = Salient
      | isJust (diagnosticFields (evidenceText text)) = DiagnosticForm
      | not (readable text) = OpaqueLine
      | Just (sampleOffset stored) == ending = FinalLine
      | Just (sampleOffset stored) == beginning = InitialLine
      | otherwise = InteriorLine
    line = labelCause . Cause source OperationFact
    render = map line . showText charset
    retained = case pieces of
      [front, back] | streamTruncated output ->
        render front ++ [line "output omitted between retained portions"] ++ extra ++ render back
      _ -> concatMap render pieces
    extra = concatMap (render . sampleText) (streamExtraSamples output)

streamIssue :: Charset -> StreamEnd -> Maybe String
streamIssue charset ending = case ending of
  Complete -> Nothing
  PipeStillOpen -> Just "capture incomplete: pipe still open after exit"
  ReadFailed why -> Just ("capture incomplete: " ++ unwords (showText charset (pathBytes why)))
