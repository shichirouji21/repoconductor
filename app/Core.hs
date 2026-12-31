{-# LANGUAGE OverloadedStrings #-}

module Core (runConductor, ConductorState(..), ConductorStateT) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (link, withAsync)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, modifyTVar')
import Control.Exception (IOException, SomeException, catch, evaluate, try)
import GHC.Clock (getMonotonicTimeNSec)
import qualified Journal
import Control.Monad (filterM, unless, when)
import Control.Monad.State (StateT, get, liftIO, modify, put)
import Data.ByteString (ByteString)
import Data.Char (toLower)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (catMaybes, maybeToList)
import Data.List (find, isPrefixOf, mapAccumL, nubBy, partition, sortOn)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import qualified Data.Set as Set
import System.Directory (doesDirectoryExist, doesPathExist, getCurrentDirectory, listDirectory, makeAbsolute, pathIsSymbolicLink)
import System.FilePath ((</>))
import System.Exit (ExitCode(..), die, exitWith)
import System.IO (hFlush, hPutStr, stderr, stdout)
import System.IO.Error (eofErrorType, mkIOError)
import System.Process (CreateProcess(..), proc, shell, waitForProcess, withCreateProcess)
import Capture
import Concurrency (Job(..), jobLimit, runBatch, runBounded)
import qualified GitJobs as Jobs
import GitOverlap (receivers)
import qualified GitPolicy
import Dashboard
import Navigation
import Measure (Scope(..), lookingWith, measure, troubleReport)
import qualified Taggy
import qualified Exclusions as X
import Tags.Store (Result(..), Stage(..))
import OS (getKeyAtQuestion, getMenuKey, getFreshLine, getFreshChar, getSingleChar, terminalSize, withTerminalModes, whileBusy)
import Publish.Confirm (Confirmed(..), confirm, terminalCharset)
import Publish.Decide (usableMessage)
import Publish.Git (Git, NoGit(..), asBytes, beforeMutation, openScoped, exclusions)
import Publish.Model (Decision(..), Outcome(..), Plan, planBranch, planPushAddresses, planUpstream, PushFailure(..), Trouble)
import Publish.Run (Authority(..), publishReporting)
import Publish.Screen (compactOutcome, identities, noPublication, outcomeLines, reportLines)
import Publish.Text (Charset(..), pathBytes, showName, showRepository, showText)
import Purity
  ( usesTags, tagCaption, TableWidths(..), tableHeader, displayStatusText, lineWidth, takeCells
  , filterMap, getRepoName, getPrint, safeInit, selectionLine, shareCells, showCount )
import Reading
import Static
import Types (RepoFilters(..), RepoMap, RepoStatus(..), unavailableTags, JobState(..), ConductorOptions(..), Notice(..))

data ConductorState = ConductorState {
  repoMap      :: RepoMap,
  numbers      :: Numbers,
  history      :: !Journal.History,
  tagScan      :: Taggy.Scan,
  filters      :: RepoFilters,
  mode         :: String,
  scanRoot     :: FilePath,
  notice       :: Maybe Notice,
  tagWarning   :: Maybe String,
  noGit        :: Maybe (Trouble, Trouble),  -- ^ why Git itself could not be used at the last try, and whose Git it is
  outcomes     :: Results,
  faults       :: [String],  -- ^ why nothing may be read or started any more
  options      :: ConductorOptions
}

type ConductorStateT = StateT ConductorState IO

runConductor :: ConductorStateT ()
runConductor = do
  conductorState <- get
  let opts = options conductorState
  root <- liftIO $ case optionPath opts of
                     Just userPath -> return userPath
                     Nothing       -> getCurrentDirectory
  fire root

fire :: FilePath -> ConductorStateT ()
fire root = do
  conductorState <- get
  let opts = options conductorState
  absoluteRoot <- liftIO $ makeAbsolute root
  put conductorState { scanRoot = absoluteRoot }
  let rules = Taggy.exclusions (tagScan conductorState)
  (gitFolders, skipped) <- liftIO $ discoverGitRepos rules (optionRecurse opts) absoluteRoot
  case Map.null gitFolders of
    True -> liftIO $ do
      charset <- terminalCharset
      let place = showName charset (pathBytes root)
      putStrLn $ if Set.member absoluteRoot skipped then "Scan root excluded: " ++ place
                 else "No Git repositories found under " ++ place
    False -> do
      initialize (tagScan conductorState) { Taggy.discovered = gitFolders, Taggy.pruned = skipped }
      process (startupChoice (optionStartupRefresh opts))

initialize :: Taggy.Scan -> ConductorStateT ()
initialize initial = do
  state <- get
  config <- liftIO (try Taggy.tagPath)
  let roots = Taggy.discovered initial
  (frozen, tags) <- liftIO $ case config of
    Left e -> return (initial, Map.map (const (Left (show (e :: IOException)))) roots)
    Right path -> Taggy.initialView path initial
  let fresh _ = RepoStatus NotRead [] Nothing Nothing JobIdle
  put state { repoMap = applyView tags (Map.map fresh roots), numbers = pathReferences roots, tagScan = frozen }

applyView :: Taggy.View -> RepoMap -> RepoMap
applyView tags = Map.mapWithKey update
  where
    update path status = case Map.lookup path tags of
      Just (Right labels) -> status { statusTags = labels, tagProblem = Nothing }
      Just (Left why) -> status { tagProblem = Just why }
      Nothing -> status { tagProblem = Just "missing scan identity" }

-- The same decision precedes a marker in all three cases: the root,
-- a recursive step, and an immediate child with recursion turned off.
discoverGitRepos :: X.Rules -> Bool -> FilePath -> IO (Taggy.Observations, Set.Set FilePath)
discoverGitRepos rules recurse = visit True
  where
    visit descend path = do
      ignored <- X.excluded rules path >>= either die return
      if ignored then return (Map.empty, Set.singleton path) else do
        found <- doesPathExist (path </> ".git")
        if found then do
          identity <- Taggy.discoverWith rules path
          return (Map.singleton path identity, Set.empty)
        else if not descend then return mempty else do
          childDirs <- listChildDirectories path
          mconcat <$> mapM (visit recurse) childDirs

    listChildDirectories dir = do
      result <- try (listDirectory dir) :: IO (Either SomeException [FilePath])
      case result of
        Left _ -> return []
        Right names -> filterM shouldSearch [dir </> name | name <- names, name /= ".git"]

    shouldSearch path = do
      isDir <- doesDirectoryExist path
      if not isDir
        then return False
        else do
          isLink <- pathIsSymbolicLink path
          return (not isLink)

-- Manual and lazygit retain their own terminal and scheduling rules.
runManual :: Dispatch -> String -> FilePath -> IO (Journal.Work, Maybe String)
runManual permit text directory = do
  started <- getMonotonicTimeNSec
  denial <- newIORef Nothing
  let check = do
        answer <- permit directory
        case answer of
          Left why -> writeIORef denial (Just why)
          Right () -> return ()
        return answer
      launch = captureManual check (shell text) { cwd = Just directory }
      observe = do
        result <- launch
        refused <- readIORef denial
        return (maybe (Journal.Observed result) Journal.Refused refused, Nothing)
      lost (LostChild why known) =
        return (maybe (Journal.Unknown "lost child process") Journal.Observed known, Just why)
  (outcome,problem) <- observe `catch` lost
  ended <- getMonotonicTimeNSec
  return (Journal.Work (Just (ended - started)) outcome problem, problem)

-- Completion order cannot change either the report association or the
-- order in the Journal. Settle both before deciding whether it is safe
-- to start the refresh or read another key.
manual :: Charset -> Dispatch -> String -> [FilePath] -> ConductorStateT ()
manual _ _ _ [] = modify (\s -> s { notice = Just (Notice ["No repositories selected. Manual did not run."]) })
manual charset permit text targets = do
  cmd <- liftIO (evaluate (Journal.command text))
  let stopped started = Journal.Work Nothing (if started then Journal.Interrupted else Journal.Unstarted) Nothing
      unknown why = Journal.Work Nothing (Journal.Unknown why) Nothing
  finished <- runWithProgress "Running" targets (jobResult . Journal.stateOf) stopped (runManual permit text)
  state <- get
  let results = [(p,either unknown id answer) | (p,answer) <- finished]
      reports' = Map.fromAscList [(p, Just $! Journal.report charset work) | (p,work) <- results]
      (recent,message) = Journal.record cmd results (history state)
  recent `seq` reports' `seq` put state
    { history = recent, notice = Just (ManualSummary message)
    , outcomes = recordActions reports' (outcomes state) }

-- One after the other. The next one needs a terminal that is in order.
runLazygit :: Charset -> Dispatch -> [FilePath] -> ConductorStateT [(FilePath, Either String Report)]
runLazygit _ _ [] = return []
runLazygit charset permit (directory : rest) = do
  (report, trouble) <- liftIO $ withTerminalModes $ do
    allowed <- permit directory
    case allowed of
      Left why -> return (internalFailure charset label why)
      Right () -> do
        invoked <- tryIO $
          withCreateProcess (proc "lazygit" []) { cwd = Just directory } $ \_ _ _ child -> waitForProcess child
        return (commandReport charset label (either (LaunchFailed . show) (\code -> Exited code noOutput) invoked))
  unsafe trouble
  others <- if trouble == Nothing then runLazygit charset permit rest
    else return [(path, Right (troubleReport charset label "Not started")) | path <- rest]
  return ((directory, Right report) : others)
  where
    label = actionName Lazygit
    noOutput = let empty = Stream [] [] False Complete (0, True) False in Captured empty empty Nothing NoFeed

-- | Remembers a reason to stop reading from the terminal and starting work.
unsafe :: Maybe String -> ConductorStateT ()
unsafe = mapM_ (\why -> modify (\state -> state { faults = faults state ++ [why] }))

-- | Called when the outcomes of the last step are in the state. If there is a reason to stop, it says what is known
-- and ends the program. The dashboard would read the next key from a terminal, or start the next job in a repository,
-- of which nobody knows the state.
leaveIfUnsafe :: Charset -> ConductorStateT ()
leaveIfUnsafe charset = do
  state <- get
  unless (null (faults state)) $ liftIO $ do
    let names = Map.fromList (identities charset (scanRoot state) (Map.keys (repoMap state)))
        text = ["RepoConductor stops here. It " ++ List.intercalate ", and it " (faults state) ++ "."]
          ++ maybe [] stopped (notice state)
          ++ concat [fullReport (reference (numbers state Map.! path) ++ " " ++ names Map.! path ++ " | " ++ phaseTitle entry) entry | (path, entry) <- reports (outcomes state)]
    _ <- tryIO (hFlush stdout)
    _ <- tryIO (hPutStr stderr (unlines ("" : map stripColors text)) >> hFlush stderr)
    exitWith (ExitFailure 1)
  where
    stopped (Notice text) = text
    stopped (ManualSummary message) = [message ++ " Session ended. Journal unavailable."]

runBuiltIn :: X.Rules -> Charset -> Jobs.Targets -> RepoAction -> [FilePath] -> ConductorStateT [(FilePath, Either String Report)]
runBuiltIn rules charset selected action paths =
  withProgress label paths reportState $ \limit start finish -> do
    acquired <- openScoped rules
    let prepare path = runExceptT $ do
          how <- either (throwError . noGitReason) return acquired
          overlap <- Jobs.discover selected how action path
          return (how,overlap)
        refused = refusedReport charset (actionName action)
        outcome = either (Left . pathBytes) id
        preflight path result = case outcome result of
          Left why -> finish path (Right (refused why))
          Right _ -> return ()
        ready (path, how, overlap) = do
          known <- newIORef Nothing
          return $ Jobs.scheduled selected False path overlap
            (do ended <- reportingLoss charset (actionName action) $ do
                  resultOfGit <- runExceptT (Jobs.execute selected how action path overlap)
                  return (either refused (credentialAdvice . commandReport charset (actionName action)) resultOfGit)
                ended <$ writeIORef known (Just (fst ended)))
            (\started -> maybe (stoppedReport charset (actionName action) started) id <$> readIORef known)
    prepared <- runBounded limit [(p,prepare p) | p <- paths] (const (return ())) preflight
    let failures = [(p,Right (refused why)) | (p,result) <- prepared, Left why <- [outcome result]]
    admitted <- mapM ready [(p,how,overlap) | (p,result) <- prepared, Right (how,overlap) <- [outcome result]]
    (finished, reasons) <- runBatch limit admitted start finish
    -- Both lists use the original Map keys. Preflight failures are already
    -- settled and never consume an execution slot.
    return (sortOn fst (failures ++ finished), reasons)
  where
    label = case action of Fetch -> "Fetching"; Pull -> "Pulling"; _ -> "Switching"

-- | A command that has ended may have left somebody behind who still writes. Keep its report, and hand on the reason
-- why nothing may be started now.
reportingLoss :: Charset -> String -> IO Report -> IO (Report, Maybe String)
reportingLoss charset label work = ((\report -> (report, Nothing)) <$> work) `catch` \(LostChild why known) ->
  return (maybe (troubleReport charset label (pathBytes ("RepoConductor " ++ why))) (withCause why . commandReport charset label) known, Just why)
  where
    withCause why report = report { summary = line : summary report, detail = detail report ++ [line]
                                  , explanations = operationCause line : explanations report }
      where line = "RepoConductor " ++ why

-- | An action that was refused before it ran.
refusedReport :: Charset -> String -> Trouble -> Report
refusedReport charset label reason = troubleReport charset label ("Not started. " <> reason)

stoppedReport :: Charset -> String -> Bool -> Report
stoppedReport charset label started = troubleReport charset label $
  if started then "Interrupted, because the batch had to stop. What it changed is not known"
             else "Not started, because the batch had to stop"

credentialAdvice :: Report -> Report
credentialAdvice report
  | failed report && any auth (detail report ++ summary report) =
      report { summary = hint : summary report, detail = detail report ++ [hint]
             , explanations = explanations report ++ [operationCause hint] }
  | otherwise = report
  where
    hint = unwords (showText AsciiOnly GitPolicy.advice)
    auth line = any (\term -> term `List.isInfixOf` map toLower line)
      ["terminal prompts disabled", "authentication failed", "could not read username", "could not read password"
      , "permission denied (publickey", "credential", "askpass", "interactive input"]

reportState :: Report -> JobState
reportState = jobResult . resultState

jobResult :: ReportResult -> JobState
jobResult result = case result of
  Failed -> JobErr ""
  SucceededWithWarning -> JobWarn
  Succeeded -> JobOk

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

isEnter :: Char -> Bool
isEnter char = char == '\r' || char == '\n'

-- | The live map and renderer belong to this pass. Settled rows use the saved results.
runWithProgress
  :: String -> [FilePath] -> (a -> JobState) -> (Bool -> a) -> (FilePath -> IO (a, Maybe String))
  -> ConductorStateT [(FilePath, Either String a)]
runWithProgress label targets jobState stopped work =
  withProgress label targets jobState $ \limit start finish ->
    runBatch limit [Job p (Nothing :: Maybe ()) Set.empty (work p) (return . stopped) | p <- targets] start finish

withProgress
  :: String -> [FilePath] -> (a -> JobState)
  -> (Int -> (FilePath -> IO ()) -> (FilePath -> Either String a -> IO ()) -> IO ([(FilePath, Either String a)], [String]))
  -> ConductorStateT [(FilePath, Either String a)]
withProgress label targets jobState schedule
  | null targets = return []
  | otherwise = do
      state <- get
      (results, troubles) <- liftIO $ do
        let mark key value = Map.adjust (\status -> status { statusJob = value }) key
        live <- newTVarIO (foldr (\key -> mark key JobPending) (repoMap state) targets)
        limit <- jobCap (options state)
        let set key = atomically . modifyTVar' live . mark key
        -- A screen that cannot be written is no reason to interrupt Git.
        lost <- newIORef Nothing
        let drawing = renderLoop (numbers state) label live `catch` \problem ->
              writeIORef lost (Just ("could not draw the dashboard (" ++ show (problem :: IOException) ++ ")"))
        ((settledJobs, reasons), trouble) <- whileBusy $ withAsync drawing $ \renderer -> do
          link renderer
          schedule limit
            (\path -> set path JobRunning) (\path -> set path . either JobErr jobState)
        undrawn <- readIORef lost
        return (settledJobs, take 1 reasons ++ catMaybes [undrawn, trouble])
      mapM_ (unsafe . Just) troubles
      return results

jobCap :: ConductorOptions -> IO Int
jobCap opts = case optionJobs opts of
  Just userLimit | userLimit > 0 -> return userLimit
  _ -> jobLimit

renderLoop :: Numbers -> String -> TVar RepoMap -> IO ()
renderLoop ids label live = terminalCharset >>= \charset -> loop charset Nothing
  where
    loop charset previous = do
      snapshot <- readTVarIO live
      when (Just snapshot /= previous) $ do
        putStr clearScreen
        (width, height) <- maybe (100, 40) id <$> terminalSize
        let (widths, captions, _) = tableLayout charset width snapshot snapshot
            heading = [header, "", label ++ " ...", "", tableHeader widths, ""]
            room = height - 1 - screenRows width heading
            lines' = rows charset ids widths captions snapshot
            priority (_,status) = case statusJob status of
              JobRunning -> 0 :: Int
              JobErr _ -> 1
              JobWarn -> 2
              JobPending -> 3
              _ -> 4
            ranked = [getPrint charset widths (ids Map.! path) (captions Map.! path) status
                     | (path,status) <- sortOn priority (Map.toAscList snapshot)]
            limit = max 0 (room - 1)
            part = fitLines width limit ranked
            amount = "Showing " ++ show (length part) ++ " of " ++ show (Map.size snapshot)
            busy | room <= 1 = fitLines width (height - 1) [label ++ " ...", "Resize"]
                 | screenRows width lines' <= room = heading ++ lines'
                 | otherwise = heading ++ part ++ [clipLine width amount]
        mapM_ putStrLn busy
        hFlush stdout
      threadDelay 100000
      loop charset (Just snapshot)

rows :: Charset -> Numbers -> TableWidths -> Map.Map FilePath String -> RepoMap -> [String]
rows charset ids widths names visible =
  [getPrint charset widths (ids Map.! path) (names Map.! path) value | (path, value) <- Map.toAscList visible]

-- The scan fixes the path set before any action. Tags, status and filters
-- change the view, so a reference continues to identify the same path.
type Numbers = Map.Map FilePath Int

pathReferences :: Map.Map FilePath a -> Numbers
pathReferences repos = Map.fromAscList (zip (Map.keys repos) [1..])

reference :: Int -> String
reference n = "[#" ++ show n ++ "]"

duplicateNames :: RepoMap -> Map.Map String Int
duplicateNames repos = Map.fromListWith (+) [(getRepoName path, 1) | path <- Map.keys repos]

data Column = NameColumn | BranchColumn | StatusColumn | TagColumn
  deriving (Eq, Ord)

-- Geometry depends only on the visible repositories. References belong to
-- the whole scan and are never part of filtering or action selection.
tableLayout :: Charset -> Int -> RepoMap -> RepoMap
  -> (TableWidths, Map.Map FilePath String, [FilePath])
tableLayout charset width allRepos visible = (widths, captions, map fst (filter needsDetails shown))
  where
    digits = length (show (Map.size allRepos))
    duplicates = duplicateNames allRepos
    statuses = Map.elems visible
    observations = map statusObservation statuses
    -- In a narrow terminal the state needs the cells more than small numbers do.
    numberWidth = maximum ((if width < 60 then 2 else 4) : [length (showCount (cell observation)) | observation <- observations
                                                         , cell <- [behindCell, aheadCell, changedCell]])
    branchName = displayStatusText charset . branchText . statusObservation
    tagNames = displayStatusText charset . tagCaption
    widest title texts = maximum (map lineWidth (title : texts))
    wantedName = widest "Name" (map plain (Map.keys visible))
    wantedBranch = widest "Branch" (map branchName statuses)
    wantedStatus = widest "Status" (map (fst . statusLabel maxBound) observations)
    wantedTag = widest "Tag" (map tagNames statuses)
    -- What tells a repository and its state apart comes first, and the rest of a long name last.
    granted = shareCells (max 4 (width - (digits + 3 * numberWidth + 5 + 8)))
      [ (NameColumn, 4), (StatusColumn, min 11 wantedStatus), (NameColumn, min 16 wantedName)
      , (BranchColumn, min 8 wantedBranch), (TagColumn, min 5 wantedTag), (StatusColumn, min 24 wantedStatus)
      , (BranchColumn, min 15 wantedBranch), (TagColumn, min 12 wantedTag), (NameColumn, wantedName) ]
    cells column = Map.findWithDefault 0 column granted
    (nameLimit, branchWidth, statusWidth, tagWidth) = (cells NameColumn, cells BranchColumn, cells StatusColumn, cells TagColumn)
    shown = Map.toAscList visible
    plain path = showRepository charset (pathBytes (getRepoName path))
    duplicated path = Map.findWithDefault 0 (getRepoName path) duplicates > 1
    refer path = duplicated path || lineWidth (plain path) > nameLimit || plain path /= getRepoName path
    captions = Map.mapWithKey (\path _ -> clipLine nameLimit (plain path)) visible
    nameWidth = maximum (4 : map lineWidth (Map.elems captions))
    widths = TableWidths digits nameWidth branchWidth statusWidth numberWidth tagWidth
    needsDetails (path, status) = refer path
      || lineWidth (branchName status) > branchWidth
      || not (snd (statusLabel statusWidth (statusObservation status)))
      || lineWidth (tagNames status) > tagWidth

internalFailure :: Charset -> String -> String -> Report
internalFailure charset label reason = troubleReport charset label (pathBytes reason)

-- ---------------------------------------------------------------------------
-- Commit & Push

-- | Asks for a message, shows what would happen and does it only after a fresh yes. The confirmed plan is handed on
-- as a value; no text that is typed or stored anywhere else leads to 'publish'.
commitAndPush :: Jobs.Targets -> [FilePath] -> ConductorStateT (Maybe [FilePath])
commitAndPush permit candidates = do
  message <- liftIO (getFreshLine "Message: ")
  state <- get
  let notify :: [String] -> ConductorStateT (Maybe [FilePath])
      notify text = do
        put state { notice = Just (Notice text) }
        return Nothing
  if not (usableMessage message) then notify ["Commit & Push cancelled: no message.", noPublication]
    else if null candidates then notify ["Commit & Push: no repository is shown.", noPublication]
    else do
      charset <- liftIO terminalCharset
      (opened, unrestored) <- liftIO (whileBusy (openScoped (rulesOf state)))
      unsafe unrestored
      leaveIfUnsafe charset
      case opened of
        Left why -> notify ("Commit & Push: Git cannot be used." : noPublication : showText charset (noGitReason why))
        Right how -> do
          let names = identities charset (scanRoot state) candidates
          messageBytes <- liftIO $ asBytes message
          limit <- liftIO $ jobCap (options state)
          answer <- liftIO $ confirm permit how limit charset names messageBytes
          case answer of
            Left why -> notify why
            Right confirmed -> do
              carryOut permit charset how messageBytes names confirmed
              return (Just candidates)

carryOut :: Jobs.Targets -> Charset -> Git -> ByteString -> [(FilePath, String)] -> Confirmed -> ConductorStateT ()
carryOut selected charset how message names (Confirmed inclusion decisions claims) = do
  let job (directory, plan) = do
        captured <- newIORef []
        effect <- newIORef NotStarted
        let saying outcome = (\diagnostics -> (outcome, reverse diagnostics)) <$> readIORef captured
            stopped started = readIORef effect >>= saying . ($ (if started then "interrupted, because the batch had to stop"
                                                                         else "the batch had to stop"))
        return $ case Map.lookup directory claims of
         Nothing -> Job directory Nothing Set.empty (return ((Broken "Missing confirmed destination",[]),Nothing)) stopped
         Just overlap -> flip (Jobs.scheduled selected True directory overlap) stopped $ do
          let report label command = modifyIORef' captured (credentialAdvice (commandReport charset label command) :)
              destination = do
                now <- ExceptT (receivers (exclusions how) directory (planPushAddresses plan))
                unless (now == overlap) (throwError "Local push destination changed since preview")
              reaching permit = runExceptT $ do
                acting <- ExceptT permit
                destination
                Jobs.current selected directory
                return (beforeMutation (runExceptT destination) acting)
          permitted <- Jobs.authority selected how OwnWorktree directory [planBranch plan, planUpstream plan]
          (outcome, reason) <- publishReporting effect report permitted
            { observing = reaching (observing permitted), allowing = reaching . allowing permitted }
            inclusion message directory plan
          described <- saying outcome
          return (described, reason)
  jobs <- liftIO (mapM job (Map.toAscList plans))
  finished <- withProgress "Committing and pushing" (Map.keys plans) (stateOf . fst) $ \limit start finish ->
    runBatch limit jobs start finish
  state <- get
  let attempted = Map.fromList [(directory, either (\why -> (Broken (pathBytes why), [])) id item)
                               | (directory, item) <- finished]
      byPath = Map.fromList decisions
      entries =
        [ (directory, name, plan, outcome, diagnostics)
        | (directory, name) <- names
        , Just decision <- [Map.lookup directory byPath]
        , let plan = Map.lookup directory plans
              (outcome, diagnostics) = Map.findWithDefault (AsPreviewed decision, []) directory attempted ]
      report = reportLines charset [(name, plan, outcome) | (_, name, plan, outcome, _) <- entries]
      recorded = Map.fromList
        [ (directory, fmap (publicationReport plan outcome diagnostics) (publicationResult outcome))
        | (directory, _, plan, outcome, diagnostics) <- entries ]
  put state { outcomes = recordActions recorded (outcomes state), notice = Just (Notice report) }
  leaveIfUnsafe charset
  where
    plans = Map.fromList [(directory, plan) | (directory, Publish plan) <- decisions]
    stateOf outcome = if publicationResult outcome == Just True then JobOk else JobErr "publish"
    publicationReport plan outcome diagnostics success =
      let warnings = concatMap diagnosticWarnings diagnostics
          body = ["Published (capture incomplete)" | warned] ++ outcomeLines charset plan outcome
          warned = success && any ((== SucceededWithWarning) . resultState) diagnostics
          result
            | warned = SucceededWithWarning
            | success = Succeeded
            | otherwise = Failed
          causes
            | warned = [operationCause "Published (capture incomplete)"]
            | otherwise = publicationCauses charset plan outcome diagnostics
      in Report "Commit & Push" result (take 3 body ++ warnings) (body ++ concatMap diagnosticDetails diagnostics)
           causes [] warnings
    diagnosticWarnings report = map ((operation report ++ " | ") ++) (captureWarnings report)
    diagnosticDetails report =
      [operation report ++ " | " ++ line | line <- if null (detail report) then summary report else detail report]

-- | Attach only evidence from the mutation named by the outcome. The compact
-- state itself is authoritative even when the report has one available row.
publicationCauses :: Charset -> Maybe Plan -> Outcome -> [Report] -> [Cause]
publicationCauses charset plan outcome diagnostics = operationCause heading : evidence
  where
    (outcomeHeading, reasons) = compactOutcome charset plan outcome
    indexAddFailed = case outcome of
      NotCommitted _ _ -> any ((== "Index add") . operation) diagnostics
        && all ((/= "Commit") . operation) diagnostics
      _ -> False
    heading = if indexAddFailed then "Index add failed, no commit" else outcomeHeading
    stage = case outcome of
      NotCommitted _ _ -> Just (if indexAddFailed then "Index add" else "Commit")
      IndexFailed preceding _ _ -> Just (maybe "Index add" (const "Index cleanup") preceding)
      NotPushed _ (PushFailed _) _ -> Just "Push"
      _ -> Nothing
    commandCauses = concatMap explanations (filter (\report -> Just (operation report) == stage) diagnostics)
    evidence = if null commandCauses then map operationCause reasons else commandCauses

-- ---------------------------------------------------------------------------
-- Main loop

-- | Selection of a review target gives no authority to adopt anything.
chooseReview :: Numbers -> [FilePath] -> IO (Maybe FilePath)
chooseReview _ [] = return Nothing
chooseReview _ [one] = return (Just one)
chooseReview ids targets = do
  let choices = [(show (ids Map.! p),p) | p <- targets]
  mapM_ (\(number,p) -> putStrLn (number ++ "  " ++ show p)) choices
  (`lookup` choices) <$> getFreshLine "Repository number to review (Enter cancels):"

-- No lock over input. Only a fresh yes at this preview binds these sources.
askForReview :: Taggy.Review -> IO (Either String (Maybe Char))
askForReview question = do
  putStr clearScreen
  mapM_ putStrLn (Taggy.describe question)
  getKeyAtQuestion (putStr "Use these local tags? y = bind, any other key = cancel: ")

-- The caller freezes the selection before presenting any further questions.
-- A newly matching row can appear on redraw but is never added to this edit.
changeTags :: Charset -> [FilePath] -> Maybe TagEdit -> ConductorStateT ()
changeTags charset targets request = do
  state <- get
  let roots = tagScan state
      notify :: ConductorState -> String -> ConductorStateT ()
      notify current message = put current { notice = Just (Notice [message]) }
      safe = unwords . showText charset . pathBytes
      waiting Waiting = putStrLn "Waiting for another tag editor..." >> hFlush stdout
      waiting _ = return ()
      shown current (frozen,tags) = current
        { repoMap = applyView tags (repoMap current), tagScan = frozen }
      finish :: ConductorState -> FilePath -> (Result, Maybe (Taggy.Scan,Taggy.View)) -> ConductorStateT ()
      finish previous path (result,view) = case result of
        NotSaved why -> do
          -- A refused batch can leave some rows fully usable. Keep the last
          -- displayed labels, excluding only rows we cannot confirm.
          (frozen,latest) <- liftIO $ maybe (Taggy.initialView path (tagScan previous)) return view
          let retain p old = case Map.lookup p latest of
                Just (Right labels) | statusTags old == labels -> old
                Just (Left reason) -> old { tagProblem = Just reason }
                _ -> old { tagProblem = Just "tags may be stale. Rescan before using them" }
          put previous { repoMap = Map.mapWithKey retain (repoMap previous), tagScan = frozen
                       , tagWarning = Just ("Tags not saved. " ++ safe why ++ ". Check the store and retry.") }
        _ -> do
          let current = maybe previous (shown previous) view
              warning = case result of
                Saved (why:more) -> Just ("Tags saved. Check cleanup. " ++ safe (unwords (why:more)))
                _ -> Nothing
          put current { tagWarning = warning }
      review path p = do
        (snapshot,proposal) <- liftIO $ Taggy.reviewView path roots p
        let observed = shown state snapshot
        case proposal of
          Left why -> notify observed (safe why)
          Right consent -> do
            response <- liftIO (tryIO (askForReview consent))
            case response of
              Right (Right (Just 'y')) ->
                liftIO (Taggy.adoptView waiting path (tagScan observed) consent) >>= finish observed path
              _ -> do
                -- The preview was a real observation even if declined. A
                -- path or the store may also have changed during the prompt.
                now <- liftIO $ Taggy.initialView path (tagScan observed)
                let cause = case response of
                      Left e -> "Tag review refused. " ++ safe (show e)
                      Right (Left why) -> "Tag review refused. " ++ safe why
                      _ -> "Tag review cancelled"
                notify (shown observed now) cause
  if null targets then notify state "No repositories selected. Clear filters to review unavailable tags."
  else do
    config <- liftIO (tryIO Taggy.tagPath)
    case config of
      Left e -> put state
        { repoMap = Map.map (\r -> r { tagProblem = Just (show e) }) (repoMap state)
        , tagWarning = Just "Tags not saved. Check the configuration directory." }
      Right path -> case request of
        Just edit -> liftIO (Taggy.editView waiting path roots targets edit) >>= finish state path
        Nothing -> do
          selection <- liftIO (tryIO (chooseReview (numbers state) targets))
          case selection of
            Left e -> notify state ("Tag review refused. " ++ safe (show e))
            Right Nothing -> notify state "Tag review cancelled"
            Right (Just p) -> review path p


-- A refusal while queued belongs to the scan even if the name is restored
-- before the dashboard next draws. Keep it through repeated previews too.
type Dispatch = FilePath -> IO (Either String ())

rulesOf :: ConductorState -> X.Rules
rulesOf = Taggy.exclusions . tagScan

dispatch :: ConductorState -> TVar (Map.Map FilePath String) -> Dispatch
dispatch state refused p = do
  allowed <- X.permitDirectory (rulesOf state) p
  either (return . Left) (const (checkTags state refused p)) allowed

checkTags :: ConductorState -> TVar (Map.Map FilePath String) -> Dispatch
checkTags state refused p
  | not (usesTags (filters state)) = return (Right ())
  | otherwise = do
      prior <- Map.lookup p <$> readTVarIO refused
      case prior of
        Just why -> return (Left why)
        Nothing -> do
          check <- Taggy.verify (tagScan state) p
          case check of
            Right () -> return (Right ())
            Left why -> do
              let cause = "Tag selection refused. " ++ why
              atomically (modifyTVar' refused (Map.insert p cause))
              return (Left cause)


process :: Choice -> ConductorStateT ()
process choice = do
  state <- get
  refusals <- liftIO (newTVarIO Map.empty)
  let permit = dispatch state refusals
      shown = filterMap (repoMap state) (filters state)
      targets = Map.keys shown
      bind = liftIO (Jobs.freeze (tagScan state) permit targets)
  charset <- liftIO terminalCharset
  confirmed <- case choice of
    NoWork -> return Nothing
    Update -> return Nothing
    EditTags edit -> changeTags charset targets (Just edit) >> return Nothing
    ReviewTags -> changeTags charset targets Nothing >> return Nothing
    Run action -> do
      case action of
        Manual text -> manual charset permit text targets
        _ -> do
          result <- case action of
            Lazygit -> runLazygit charset permit targets
            _ -> do
              selected <- bind
              requested <- case action of
                Switch _ -> liftIO $ Switch <$> getFreshLine "Branch: "
                _ -> return action
              runBuiltIn (rulesOf state) charset selected requested targets
          let recorded = Map.fromList
                [(path, Just (either (internalFailure charset (actionName action)) id outcome)) | (path, outcome) <- result]
          modify (\now -> now { outcomes = recordActions recorded (outcomes now) })
      leaveIfUnsafe charset
      return Nothing
    CommitAndPush -> bind >>= (\selected -> commitAndPush selected targets)
  refused <- liftIO (readTVarIO refusals)
  when (not (Map.null refused)) $ do
    latest <- get
    let mark row why = row { tagProblem = Just why }
    put latest { repoMap = Map.intersectionWith mark (repoMap latest) refused `Map.union` repoMap latest }
  refresh charset (refreshTargets choice (Map.keys (repoMap state)) targets confirmed)
  redraw charset False Overview

-- | Measures these repositories once. Each settles by itself: a success replaces its reading and clears its status
-- error, and a failure leaves the last reading, marked as stale.
refresh :: Charset -> [FilePath] -> ConductorStateT ()
refresh _ [] = return ()
refresh charset targets = do
  state <- get
  (acquired, trouble) <- liftIO (whileBusy (openScoped (rulesOf state) >>= traverse lookingWith))
  unsafe trouble
  leaveIfUnsafe charset
  modify $ \current -> current { noGit = either (\why -> (,) (noGitReason why) <$> aboutGit why) (const Nothing) acquired }
  -- A queued worker can start on a different directory, or finish on the
  -- original one after reading a replacement. Preserve M4's status either
  -- way. Only a verified reading may be combined with the scan's labels.
  let verify = Taggy.verify (tagScan state)
      measureOne path = do
        before <- verify path
        reading <- either (return . Left . troubleReport charset "Status" . noGitReason)
                    (\how -> measure charset how path) acquired
        after <- verify path
        return (reading,before >> after)
      job = either (JobErr . operation) (const JobOk) . fst
  result <- runWithProgress "Refreshing" targets job (\started -> (Left (stoppedReport charset "Status" started), Left "unverified status owner"))
    (fmap (\measured -> (measured, Nothing)) . measureOne)
  let failure why = (Left (internalFailure charset "Status" why),Left "unverified status owner")
      settled = Map.fromList [(path, either failure id item) | (path, item) <- result]
      reportsByPath = Map.map (either Just (const Nothing) . fst) settled
      observe path status = do
        atSettlement <- verify path
        let retain problem = case atSettlement of
              Left why -> Just why
              Right () -> problem
        return $ case Map.lookup path settled of
          Nothing -> status { statusOwnerProblem = retain (statusOwnerProblem status) }
          Just (reading,handoff) ->
            let association = case handoff >> atSettlement of
                  Left why -> Just why
                  Right () -> case reading of
                    Right _ -> Nothing
                    Left _ -> statusOwnerProblem status
            in status { statusObservation = settle (either (const Nothing) Just reading) (statusObservation status)
                      , statusOwnerProblem = association }
  verified <- liftIO $ Map.traverseWithKey observe (repoMap state)
  modify (\now -> now { repoMap = verified, outcomes = recordStatus reportsByPath (outcomes state) })
  leaveIfUnsafe charset


-- | An action and how it ended, as a heading.
phaseTitle :: Recent -> String
phaseTitle entry = operation (latestReport entry)
  ++ (if earlier entry then " (earlier)" else "") ++ case resultState (latestReport entry) of
    Failed -> " | err"
    SucceededWithWarning -> " | warn"
    Succeeded -> ""

visibleSummary :: Report -> [String]
visibleSummary report = case summary report of
  [] -> ["Succeeded"]
  line : rest | "Exited with status " `isPrefixOf` line && not (null rest) -> rest ++ [line]
  lines' -> lines'

fullReport :: String -> Recent -> [String]
fullReport title entry = title : map ("  " ++) (if null (detail report) then visibleSummary report else detail report)
  where report = latestReport entry

redraw :: Charset -> Bool -> View -> ConductorStateT ()
redraw charset fresh view = draw charset fresh view Nothing

draw :: Charset -> Bool -> View -> Maybe PageCount -> ConductorStateT ()
draw charset fresh view previous = do
  state <- get
  size <- liftIO terminalSize
  let (width, height) = maybe (100, 40) id size
      allRepos = repoMap state
      visible = filterMap allRepos (filters state)
      settledResult path = resultAt path (outcomes state)
      mark old result = old { statusJob = case result of
        Failed -> JobErr ""
        SucceededWithWarning -> JobWarn
        Succeeded -> JobIdle }
      marked = Map.mapWithKey (\path old -> mark old (settledResult path)) visible
      isManual = (== "Manual") . operation . latestReport
      entries = [(p,e) | (p,e) <- reports (outcomes state), not (isManual e && resultState (latestReport e) == Succeeded)]
      names = Map.fromList (identities charset (scanRoot state) (Map.keys allRepos))
      references = Map.map reference (numbers state)
      (widths, captions, tableDetails) = tableLayout charset width allRepos marked
      duplicate = duplicateNames allRepos
      needsTableReference path = Map.findWithDefault 0 (getRepoName path) duplicate > 1
      rowLines = rows charset (numbers state) widths captions marked
      uncertain = [(path, why) | (path, status) <- Map.toList allRepos, Just why <- [unavailableTags status]]
      tagCauses = maybe [] (:[]) (tagWarning state) ++
        [names Map.! path ++ " | Tags unavailable. " ++ unwords (showText charset (pathBytes why))
        | (path,why) <- uncertain]
        ++ ["Tag filters exclude unavailable rows. Use T to review or check tags.shi and rescan."
           | not (null uncertain)]
      noticeLines (Notice text) = text
      noticeLines (ManualSummary message) = [message ++ " j for Journal."]
      detailNotice = maybe [] noticeLines (notice state) ++ tagCauses
      entryTitle path entry = names Map.! path ++ " | " ++ phaseTitle entry
      referencedTitle path entry = references Map.! path ++ " " ++ entryTitle path entry
      compactTitle path entry
        | lineWidth (entryTitle path entry) <= width `div` 2 && not (needsTableReference path) =
            entryTitle path entry
        | otherwise =
            let ref = references Map.! path
                phase = phaseTitle entry
                nameRoom = max 0 (width `div` 2 - lineWidth ref - lineWidth phase - 4)
                basename = showRepository charset (pathBytes (getRepoName path))
            in ref ++ (if nameRoom == 0 then "" else " " ++ clipLine nameRoom basename) ++ " | " ++ phase
      brief (path, entry) = entryTitle path entry : map ("  " ++) (visibleSummary (latestReport entry))
      expanded title (path, entry) = fullReport (title path entry) entry
      inOrder = sortOn (\(_, entry) -> (earlier entry, Down (resultState (latestReport entry)))) entries
      (attention, good) = partition ((/= Succeeded) . resultState . latestReport . snd) inOrder
      compact (path, entry) =
        let heading = compactTitle path entry
            causes = explanations (latestReport entry)
            ranked = case causes of
              first : rest | causeSource first == OperationCause -> first : rankCauses rest
              _ -> rankCauses causes
            -- Retain boundary context from either stream, but don't
            -- promote interior chatter beside a diagnostic.
            concise | isManual entry && any ((<= DiagnosticForm) . importance) ranked =
                        filter ((<= InitialLine) . importance) ranked
                    | otherwise = ranked
            (row, remaining) = compactCauses width heading (distinctCauses concise)
            extra = if isManual entry then take 2 remaining else remaining
        in (row, [(cause, associated path entry (labelCause cause)) | cause <- extra])
      associated path entry fact =
        let heading = compactTitle path entry
            room = width - lineWidth heading - 3
        in heading ++ " | " ++ clipLine (max 1 room) fact
      -- Manual keeps the complete failure report in Details only.
      -- Use the same ranked row even when the terminal has room to spare.
      overview item@(_,entry)
        | isManual entry =
            let report = latestReport entry
            in fst (compact item) : map (("  " ++) . clipLine (width - 2))
                   (outcomeFacts report ++ captureWarnings report)
        | otherwise = expanded entryTitle item
      -- What is wrong with Git itself is wrong for every repository. If that is more than one, the main screen says
      -- it once, above the other reports. The rows keep their marks and the details their reports. Only a report that is
      -- nothing but this reason goes into that line. What ran, or may have run, is shown, whatever words it repeats.
      gitReason = maybe [] (showText charset . fst) (noGit state)
      gitDetails = gitReason ++ maybe [] (showText charset . snd) (noGit state)
      ofGit (_, entry) = or [report == made charset (operation report) why
                            | (why, _) <- maybeToList (noGit state), made <- [troubleReport, refusedReport]]
        where report = latestReport entry
      (common, others) = partition ofGit attention
      (gitLines, separate)
        | Set.size (Set.fromList (map fst common)) > 1 = (gitReason, others)
        | otherwise = ([], attention)
      body = gitLines ++ concatMap overview separate ++ detailNotice ++ concatMap (expanded entryTitle) good
      tableHead = [header, "", tableHeader widths, ""]
      -- Printing the last newline advances the cursor to a further row.
      frameRoom = max 0 (height - 1)
      menu = controls width frameRoom
      fullFrame = tableHead ++ rowLines ++ [""] ++ body ++ menu
      (dashboard, overflow)
        | fits width frameRoom fullFrame = (fullFrame, False)
        | otherwise =
            let (current, older) = partition (not . earlier . snd) separate
                (currentRows, otherCauses) = unzip (map compact current)
                (noticeHead, publicationNotice) = case detailNotice of
                  "Commit & Push:" : _ -> ([], True)
                  first : _ -> ([clipLine width first], False)
                  [] -> ([], False)
                -- Of a longer reason the first line and the check, which is the last one.
                currentUnits = map (clipLine width) (take 1 gitLines ++ take 1 (reverse (drop 1 gitLines))) ++ currentRows ++ noticeHead
                olderUnits = map (fst . compact) older
                facts field (path, entry) = map (associated path entry) (field (latestReport entry))
                extra (path, entry) =
                  let report = latestReport entry
                      shown = Set.fromList (summary report ++ captureWarnings report ++ outcomeFacts report)
                  in map (associated path entry) (filter (`Set.notMember` shown) (detail report))
                previews = if optionDebug (options state) then concatMap extra (filter (not . isManual . snd) (current ++ good)) else []
                (additional, supplemental) = partition ((< RepeatedLine) . importance . fst) (concat otherCauses)
                supporting = map snd additional ++ concatMap (facts captureWarnings) current ++ olderUnits
                metadata = map snd supplemental ++ concatMap (facts outcomeFacts) current ++ previews
                  ++ map (clipLine width) (concatMap brief good)
                orderedRows = sortOn (Down . settledResult . fst) (Map.toAscList marked)
                prioritized = map printRow orderedRows
                printRow (path, row) = getPrint charset widths (numbers state Map.! path) (captions Map.! path) row
                tableCost = screenRows width prioritized
                firstRowCost = screenRows width (take 1 prioritized)
                markedRows = takeWhile ((/= Succeeded) . settledResult . fst) orderedRows
                markedCost = screenRows width (map printRow markedRows)
                noticeTitle = ["Commit & Push:" | publicationNotice]
                total = length rowLines
                scope short shown =
                  ["Showing " ++ show shown ++ " of " ++ show total ++ " selected"
                    ++ (if short then "" else " repositories") | shown < total]
                layout heading gap footer =
                  let available = frameRoom - screenRows width (heading ++ gap ++ footer)
                      place countSpace =
                        let room = max 0 (available - screenRows width countSpace)
                            primary = fitLines width (room - firstRowCost) (currentUnits ++ noticeTitle)
                            markedSpace = min (room - screenRows width primary) (max firstRowCost markedCost)
                            reportNotice
                              | not publicationNotice = []
                              | fits width (room - markedSpace - screenRows width currentUnits) detailNotice = detailNotice
                              | otherwise = noticeTitle
                            important = currentUnits ++ reportNotice ++ supporting
                            protected = fitLines width (room - markedSpace) important
                            tableReserve = min tableCost (room - screenRows width protected)
                            visibleReports = fitLines width (room - tableReserve) (important ++ metadata)
                            visibleTable = fitLines width (room - screenRows width visibleReports) prioritized
                        in (visibleTable, visibleReports, length (take (length visibleReports) important))
                      (withoutScope, _, _) = place []
                      shown = length withoutScope
                      -- An overflow count costs rows too. Check the actual
                      -- frame after reserving them, before ranking it.
                      candidate short =
                        let (table, displayed, material) = place (scope short shown)
                            n = length table
                            frame = heading ++ table ++ scope short n ++ gap ++ displayed ++ footer
                            problems = ( length (filter (`elem` currentUnits) displayed)
                                       , length (filter (`elem` olderUnits) displayed)
                                       , publicationNotice && "Commit & Push:" `elem` displayed
                                       , material, min n (length markedRows) )
                            -- Prefer the full menu unless abbreviating it
                            -- saves a problem, a marked row or the whole table.
                            score = ( total == 0 || n > 0, problems, n == total
                                    , footer == menu, not short, not (null displayed), n )
                        in [(score, frame) | fits width frameRoom frame
                                           , total == 0 || n > 0 || not (null displayed)]
                  in candidate False ++
                    if screenRows width (scope False shown) > screenRows width (scope True shown)
                      then candidate True else []
                choose best smaller = if fst smaller > fst best then smaller else best
                tight = filter (not . null) tableHead
                shortMenu = compactControls width
                layouts = layout tableHead [""] menu ++ layout tableHead [] menu ++ layout tight [] menu
                       ++ [option | length shortMenu < length menu, option <- layout tight [] shortMenu]
            in case layouts of
              [] -> (small, True)
              first : rest -> (snd (List.foldl' choose first rest), True)
      paths = Set.toAscList (Set.fromList (tableDetails ++ map fst entries ++ map fst uncertain
                               ++ if overflow then Map.keys visible else []))
      referencedPaths = concatMap repositoryDetails paths
      named path = references Map.! path ++ " " ++ names Map.! path
      repositoryDetails path =
        let status = allRepos Map.! path
        in [ named path
           , "  " ++ showName charset (pathBytes path)
           , "  Branch " ++ displayStatusText charset (branchText (statusObservation status))
           , "  Status " ++ statusDetail (statusObservation status)
           , "  Tag " ++ displayStatusText charset (tagCaption status) ]
      priorTags = [names Map.! p ++ " | Last confirmed tags " ++ show (statusTags s)
                  | (p,_) <- uncertain, let s = allRepos Map.! p, not (null (statusTags s))]
      detailBody = concatMap (wrap width) (gitDetails ++ detailNotice ++ priorTags ++ concatMap (expanded referencedTitle) attention
        ++ concatMap (expanded referencedTitle) good
        ++ (if overflow then "Repositories" : map stripColors rowLines else [])
        ++ (if null referencedPaths then [] else "Repository paths" : referencedPaths))
      small = fitLines width frameRoom (["Resize" | frameRoom > length menu] ++ menu)
      (shownView,count,top) = case view of
        Overview
          | width < 24 || not (fits width frameRoom dashboard) -> (Overview, Nothing, small)
          | otherwise -> (Overview, Nothing, dashboard)
        Details _ -> pageFrame width frameRoom view previous (if null detailBody then ["No additional details."] else detailBody)
        Journal _
          | width < 5 -> (view, Nothing, small)
          | otherwise -> pageFrame width frameRoom view previous (Journal.render width charset named (history state))
  liftIO $ do
    putStr clearScreen
    if mode state == "normal" then mapM_ putStrLn top
      else mapM_ putStrLn (tableHead ++ rowLines)
    hFlush stdout
  count `seq` getFeedback shownView count (mode state)
  where
    fits width = withinRoom
      where
        withinRoom room _ | room < 0 = False
        withinRoom _ [] = True
        withinRoom room (line : more) =
          withinRoom (room - screenRows width [line]) more

    freshKey = getMenuKey >>= maybe (ioError (mkIOError eofErrorType "menu" Nothing Nothing)) return
    getFeedback :: View -> Maybe PageCount -> String -> ConductorStateT ()
    getFeedback _ _ "fName" = editFilter "Name" filterName (\f t -> f { filterName = t })
    getFeedback _ _ "fBranch" = editFilter "Branch" filterBranch (\f t -> f { filterBranch = t })
    getFeedback _ _ "fTag" = editFilter "Tag" filterTag (\f t -> f { filterTag = t })
    getFeedback shown cached _ = do
      key <- liftIO freshKey
      case navigate shown key of
        Just next | key == 'n' || key == 'p' -> draw charset False next cached
                  | otherwise -> redraw charset False next
        Nothing -> mainKey key

    editFilter label field change = do
      state <- get
      let current = filters state
          value = field current
      liftIO $ putStrLn ("\n" ++ label ++ ": " ++ unwords (showText charset (pathBytes value)))
      key <- liftIO (if fresh then getFreshChar else getSingleChar)
      if isEnter key then put state { mode = "normal" }
        else do
          let new = if key == '\DEL' || key == '\BS' then safeInit value else value ++ [key]
          put state { filters = change current new }
      redraw charset False Overview

    mainKey userAction = do
      state <- (\current -> current { notice = Nothing }) <$> get
      put state
      let currentFilters = filters state
      case userAction of
        'f' -> do
          liftIO $ putStrLn filterOptions
          key <- liftIO freshKey
          case key of
            'a' -> put state { filters = RepoFilters False mempty mempty mempty }
            'd' -> put state { filters = currentFilters { filterDirty = not (filterDirty currentFilters) } }
            'n' -> put state { mode = "fName" }
            'b' -> put state { mode = "fBranch" }
            't' -> put state { mode = "fTag" }
            _ -> return ()
          redraw charset True Overview
        'a' -> do
          liftIO $ putStrLn (selectionLine (repoMap state) currentFilters)
          liftIO $ putStrLn actionOptions
          key <- liftIO freshKey
          choice <- case actionSelection key of
            Chosen chosen -> return chosen
            EnterBranch -> return (Run (Switch ""))
            EnterManual -> do
              liftIO $ putStrLn "Manual runs without terminal input. Use a shell or lazygit for interactive work."
              liftIO $ putStrLn "Commands, output, screen and scrollback can contain sensitive data."
              liftIO $ putStrLn "Ctrl-C or exit can end the session without a report."
              text <- liftIO (getFreshLine "Command:")
              when (null text) $ put state { notice = Just (Notice ["Manual cancelled. No command entered."]) }
              return (manualChoice text)
          process choice
        'u' -> process Update
        't' -> do
          liftIO $ putStrLn (selectionLine (repoMap state) currentFilters)
          liftIO $ putStrLn "(A)dd, (R)emove, (C)lear, (V)iew and review old tags"
          key <- liftIO freshKey
          choice <- case key of
            'a' -> tagInput AddTag
            'r' -> tagInput RemoveTag
            'c' -> return (EditTags ClearTags)
            'v' -> return ReviewTags
            _ -> return NoWork
          process choice
        'q' -> liftIO $ putStrLn goodbye
        _ -> process NoWork

    tagInput edit = EditTags . edit <$> liftIO (getFreshLine "Tag:")

-- | Fit brief causes to one row so a long line cannot bury the other stream.
-- Detail pages keep every retained byte's rendered form.
clipLine :: Int -> String -> String
clipLine width = clipWithPrefix width (width * 2 `div` 3 - 1)

clipWithPrefix :: Int -> Int -> String -> String
clipWithPrefix width prefix line = case wrap width line of
  [_] -> line
  first : _ | width < 9 -> first
  _ -> takeCells prefix line ++ "..." ++ reverse (takeCells (width - prefix - 3) (reverse line))

distinctCauses :: [Cause] -> [Cause]
distinctCauses = go Set.empty
  where
    go _ [] = []
    go seen (cause : more)
      | Set.member text seen = go seen more
      | otherwise = cause : go (Set.insert text seen) more
      where text = causeText cause

-- | Admit distinct evidence using the actual row budget and its source
-- labels. Complete short contributions first, then share the remaining space
-- among the longer ones. Details keeps the original unshortened lines.
compactCauses :: Int -> String -> [Cause] -> (String, [Cause])
compactCauses _ heading [] = (heading, [])
compactCauses width heading causes = case partition ((< RepeatedLine) . importance) causes of
  ([], _) -> layout causes []
  (readable, supplemental) -> layout readable supplemental
  where
    layout [] _ = (heading, [])
    layout (first : rest) supplemental =
      let ordered
            | causeSource first == OperationCause = first : rest
            | otherwise = case find (differentStream first) rest of
                Just other -> first : other : filter (/= other) rest
                Nothing -> first : rest
          capacity = max 1 (width - lineWidth heading)
          (selected, omitted) = admit capacity [] ordered
          sources = nubBy (==) (map (causeSource . fst) selected)
          grouped = concatMap (\source -> filter ((== source) . causeSource . fst) selected) sources
          placed = snd (mapAccumL decorate Nothing grouped)
          available = capacity - sum [lineWidth prefix | (prefix, _, _) <- placed]
          spare = max 0 (available - sum [cells | (_, _, cells) <- placed])
          (unused, partlyFilled) = mapAccumL completeIfPossible spare placed
          pending = length [() | (_, cause, cells) <- partlyFilled, cells < lineWidth (causeText cause)]
          (_, filled) = mapAccumL share (unused, pending) partlyFilled
          row = heading ++ concat (zipWith render ((length filled == 1) : repeat False) filled)
          (extended, waiting) = List.foldl' appendSupplement (row, []) supplemental
      in (extended, omitted ++ reverse waiting)
    appendSupplement (row, waiting) cause
      | lineWidth extended <= width = (extended, waiting)
      | otherwise = (row, cause : waiting)
      where extended = row ++ " | " ++ labelCause cause
    differentStream first cause = causeSource first /= OperationCause && causeSource cause /= OperationCause
      && causeSource first /= causeSource cause
    admit _ _ [] = ([], [])
    admit available seen remaining@(cause : next)
      | needed <= available =
          let (more, omitted) = admit (available - needed) (source : seen) next
          in ((cause, minimumCells) : more, omitted)
      | null seen = ([(cause, max 1 (available - 3))], next)
      | otherwise = ([], remaining)
      where
        source = causeSource cause
        prefixWidth = 3 + if not (null seen) && source `notElem` seen then lineWidth (streamLabel source) else 0
        whole = lineWidth (causeText cause)
        fragment = length ("..." :: String) + 1
        nextCells = case next of
          [] -> 0
          upcoming : _ ->
            let nextSource = causeSource upcoming
                sourceCells = if nextSource `elem` (source : seen) then 0 else lineWidth (streamLabel nextSource)
            in 3 + sourceCells + min fragment (lineWidth (causeText upcoming))
        -- Keep a complete leading explanation ahead of same-stream
        -- context, and protect the recognizable start of a salient line.
        minimumCells
          | null seen && source == OperationCause = whole
          | null seen && all ((== source) . causeSource) next && prefixWidth + whole <= available = whole
          | null seen && importance cause <= DiagnosticForm =
              min whole (max fragment ((available - prefixWidth) * 2 `div` 3))
          | prefixWidth + whole + nextCells <= available = whole
          | otherwise = min whole fragment
        needed = prefixWidth + minimumCells
    -- Group a stream's cues in the compact row so its label uses cells only
    -- once. This changes neither the recorded labels nor the order in Details.
    decorate previous (cause, cells) =
      let source = causeSource cause
          prefix = " | " ++ case previous of
            Just prior | prior /= source -> streamLabel source
            _ -> ""
      in (Just source, (prefix, cause, cells))
    streamLabel StdoutCause = "stdout "
    streamLabel StderrCause = "stderr "
    streamLabel OperationCause = ""
    completeIfPossible spare placed@(prefix, cause, cells)
      | more <= spare = (spare - more, (prefix, cause, cells + more))
      | otherwise = (spare, placed)
      where more = max 0 (lineWidth (causeText cause) - cells)
    share state@(spare, pending) placed@(prefix, cause, cells)
      | pending > 0 && wanted > 0 =
          let give = min wanted (spare `div` pending)
          in ((spare - give, pending - 1), (prefix, cause, cells + give))
      | otherwise = (state, placed)
      where wanted = lineWidth (causeText cause) - cells
    render initial (prefix, cause, cells) = prefix ++ clipped
      where
        text = causeText cause
        clipped
          | importance cause <= FactoredDiagnostic = clipLine cells text
          | initial && importance cause /= DiagnosticForm = clipWithPrefix cells ((cells - 3) `div` 2) text
          | lineWidth text <= cells = text
          | cells > 3 = "..." ++ reverse (takeCells (cells - 3) (reverse text))
          | otherwise = reverse (takeCells cells (reverse text))
