{-# LANGUAGE OverloadedStrings #-}

module Core (runConductor, ConductorState(..), ConductorStateT) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, modifyTVar')
import Control.Exception (IOException, SomeException, try)
import Control.Monad (filterM, when)
import Control.Monad.State (StateT, get, liftIO, put)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isHexDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find, isPrefixOf, mapAccumL, nubBy, partition, sortOn)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import qualified Data.Set as Set
import System.Directory (doesDirectoryExist, doesPathExist, getCurrentDirectory, listDirectory, makeAbsolute, pathIsSymbolicLink)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import System.IO.Error (eofErrorType, mkIOError)
import System.Process (CreateProcess(..), proc, shell, waitForProcess, withCreateProcess)
import Capture
import Concurrency (jobLimit, runBounded)
import Dashboard
import Taggy (readTags, addTagFiltered, removeTagFiltered, clearTagsFiltered)
import OS (getFreshKey, getSingleChar, terminalSize, withTerminalModes)
import Publish.Confirm (Confirmed(..), confirm, terminalCharset)
import Publish.Decide (usableMessage)
import Publish.Git (Git, asBytes, openGit)
import Publish.Model (Decision(..), Outcome(..), Plan, PushFailure(..))
import Publish.Run (publishReporting)
import Publish.Screen (compactOutcome, identities, outcomeLines, reportLines)
import Publish.Text (Charset, pathBytes, pathString, showRepository, showText)
import Purity
  ( TableWidths(..), tableHeader, displayStatusText, cellWidth, lineWidth, takeCells
  , filterMap, getRepoName, getPrint, safeInit )
import Static
import Types (RepoFilters(..), RepoMap, RepoStatus(..), JobState(..), ConductorOptions(..), Notice(..))

data ConductorState = ConductorState {
  repoMap      :: RepoMap,
  filters      :: RepoFilters,
  mode         :: String,
  scanRoot     :: FilePath,
  notice       :: Maybe Notice,
  outcomes     :: Results,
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
  gitFolders <- liftIO $ discoverGitRepos (optionRecurse opts) root
  case gitFolders of
    [] -> liftIO $ putStrLn $ "No Git repositories found under " ++ root
    _  -> do
      initialize gitFolders
      process (startupChoice (optionStartupRefresh opts))

initialize :: [FilePath] -> ConductorStateT ()
initialize gitFolders = do
  conductorState <- get
  tags <- liftIO $ readTags gitFolders
  let updatedRepoMap = Map.fromList
            [ (folder, RepoStatus {
                statusBranch = "",
                statusPulls = 0,
                statusPushes = 0,
                statusModified = 0,
                statusTags = tagString,
                statusJob = JobIdle
              })
            | folder <- gitFolders
            , let tagList = Map.findWithDefault [] folder tags
                  tagString = if null tagList then "" else concatMap (++ "|") (init tagList) ++ last tagList
            ]
  put conductorState { repoMap = updatedRepoMap }

discoverGitRepos :: Bool -> FilePath -> IO [FilePath]
discoverGitRepos recurse root = makeAbsolute root >>= go
  where
    go dir = do
      isRepo <- doesPathExist (dir </> ".git")
      if isRepo
        then return [dir]
        else do
          childDirs <- listChildDirectories dir
          if recurse
            then concat <$> mapM go childDirs
            else filterM isImmediateGitRepo childDirs

    isImmediateGitRepo path = doesPathExist (path </> ".git")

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

runRepoAction :: Charset -> RepoAction -> FilePath -> IO Report
runRepoAction charset action directory = commandReport charset (actionName action) <$> case action of
  Fetch -> git ["fetch"]
  Pull -> git ["pull"]
  Switch branch -> git (switchArguments branch)
  Manual text -> capture IsolatedInput Diagnostics (inDirectory (shell text))
  Lazygit -> do
    invoked <- tryIO $ withTerminalModes $ withCreateProcess (inDirectory (proc "lazygit" [])) $ \_ _ _ child ->
      waitForProcess child
    return $ either (LaunchFailed . show) (\code -> Exited code noOutput) invoked
  where
    inDirectory processSpec = processSpec { cwd = Just directory }
    git arguments = capture TerminalInput Diagnostics (inDirectory (proc "git" arguments))
    noOutput = let empty = Stream [] [] False Complete (0, True) in Captured empty empty Nothing NoFeed

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

isEnter :: Char -> Bool
isEnter char = char == '\r' || char == '\n'

-- | The live map and renderer belong to this pass. Settled rows use the saved results.
runWithProgress
  :: String -> [FilePath] -> (a -> JobState) -> (FilePath -> IO a)
  -> ConductorStateT [(FilePath, Either String a)]
runWithProgress label targets jobState work
  | null targets = return []
  | otherwise = do
      state <- get
      liftIO $ do
        let mark key value = Map.adjust (\status -> status { statusJob = value }) key
        live <- newTVarIO (foldr (\key -> mark key JobPending) (repoMap state) targets)
        limit <- jobCap (options state)
        let set key = atomically . modifyTVar' live . mark key
        withAsync (renderLoop label live) $ \_ ->
          runBounded limit [(directory, work directory) | directory <- targets]
            (\path -> set path JobRunning) (\path -> set path . either JobErr jobState)

jobCap :: ConductorOptions -> IO Int
jobCap opts = case optionJobs opts of
  Just userLimit | userLimit > 0 -> return userLimit
  _ -> jobLimit

renderLoop :: String -> TVar RepoMap -> IO ()
renderLoop label live = terminalCharset >>= \charset -> loop charset Nothing
  where
    loop charset previous = do
      snapshot <- readTVarIO live
      when (Just snapshot /= previous) $ do
        putStr clearScreen
        (width, _) <- maybe (100, 40) id <$> terminalSize
        let (widths, captions, _) = tableLayout charset width snapshot snapshot
        mapM_ putStrLn ([header, "", label ++ " ...", "", tableHeader widths, ""] ++ rows charset widths captions snapshot)
        hFlush stdout
      threadDelay 100000
      loop charset (Just snapshot)

rows :: Charset -> TableWidths -> Map.Map FilePath String -> RepoMap -> [String]
rows charset widths names visible =
  [getPrint charset widths (names Map.! path) value | (path, value) <- Map.toAscList visible]

-- The scan fixes the path set before any action. Tags, status and filters
-- change the view, so a reference continues to identify the same path.
pathReferences :: RepoMap -> Map.Map FilePath String
pathReferences repos = Map.fromList (zip (Map.keys repos) ["[#" ++ show n ++ "]" | n <- [1 :: Int ..]])

duplicateNames :: RepoMap -> Map.Map String Int
duplicateNames repos = Map.fromListWith (+) [(getRepoName path, 1) | path <- Map.keys repos]

-- Geometry depends only on the visible repositories. References belong to
-- the whole scan and are never part of filtering or action selection.
tableLayout :: Charset -> Int -> RepoMap -> RepoMap
  -> (TableWidths, Map.Map FilePath String, [FilePath])
tableLayout charset width allRepos visible = (widths, captions, map fst (filter needsDetails shown))
  where
    references = pathReferences allRepos
    duplicates = duplicateNames allRepos
    statuses = Map.elems visible
    numberWidth = maximum (4 : [length (show n) | status <- statuses,
                            n <- [statusPulls status, statusPushes status, statusModified status]])
    referenceWidth = maximum (4 : [lineWidth (references Map.! path) | path <- Map.keys visible])
    flexible = max referenceWidth (width - (3 * numberWidth + 5 + 6))
    branchWidth = min 15 (flexible - referenceWidth)
    tagWidth = min 12 (flexible - referenceWidth - branchWidth)
    nameLimit = flexible - branchWidth - tagWidth
    shown = Map.toAscList visible
    plain path = showRepository charset (pathBytes (getRepoName path))
    refer path = Map.findWithDefault 0 (getRepoName path) duplicates > 1 || lineWidth (plain path) > nameLimit
    caption path _
      | not (refer path) = plain path
      | otherwise =
          let ref = references Map.! path
              remainder = nameLimit - lineWidth ref - 1
          in ref ++ if remainder > 0 then " " ++ clipLine remainder (plain path) else ""
    captions = Map.mapWithKey caption visible
    nameWidth = maximum (4 : map lineWidth (Map.elems captions))
    widths = TableWidths nameWidth branchWidth numberWidth tagWidth
    needsDetails (path, status) = refer path
      || lineWidth (displayStatusText charset (statusBranch status)) > branchWidth
      || lineWidth (displayStatusText charset (statusTags status)) > tagWidth

-- | Required data always comes from a successfully read machine stream.
readRepoStatus :: Charset -> FilePath -> IO (Either Report (RepoStatus -> RepoStatus))
readRepoStatus charset directory = do
  porcelain <- query PorcelainLines "Status" ["status", "--porcelain=v2", "--branch", "--ahead-behind"] parseStatus
  case porcelain of
    Left report -> return (Left report)
    Right (branch, oid, behind, ahead, modified) -> do
      displayed <- if branch == "(detached)" || branch == "HEAD"
        then readExactTag oid
        else return (Right branch)
      return $ fmap (\name existing -> existing
        { statusBranch = pathString name
        , statusPulls = behind
        , statusPushes = ahead
        , statusModified = modified }) displayed
  where
    query format label args validate = do
      result <- capture (Feed "") MachineStdout (proc "git" ("-C" : directory : args))
      let report = commandReport charset label (machineFailureDiagnostics format result)
          unavailable diagnostic reason compactReason =
            let context = filter ((/= OperationCause) . causeSource) (explanations diagnostic)
            in Left diagnostic { resultState = Failed, summary = reason : summary diagnostic, detail = reason : detail diagnostic
                           , explanations = operationCause compactReason : context }
      return $ case result of
        Exited ExitSuccess output
          | resultState report == SucceededWithWarning ->
              unavailable report "Status data unavailable (capture incomplete)" "Unavailable (capture incomplete)"
          | Just bytes <- completeStdout output -> case validate bytes of
              Right value -> Right value
              Left reason -> unavailable (commandReport charset label (machineFailureDiagnostics OpaqueFacts result)) reason reason
          | otherwise -> unavailable report "Git returned no complete status data" "Git returned no complete status data"
        _ -> Left report
    readExactTag oid = do
      let label = "Status exact tag"
          object = C.unpack oid
      tags <- query RefLines label ["tag", "--points-at", object] Right
      case tags of
        Left problem -> return (Left problem)
        Right names | B.null names -> return (Right "HEAD")
        Right _ -> query RefLines label ["describe", "--tags", "--exact-match", object] exactTag
    exactTag text = case C.lines text of
      [name] | not (B.null name) -> Right name
      _ -> Left "Git did not name the exact tag"
    parseStatus bytes =
      let statusLines = C.lines bytes
          field prefix = [value | line <- statusLines, Just value <- [B.stripPrefix prefix line]]
          modified = length [line | line <- statusLines, not (B.null line), C.head line /= '#']
          number sign token = case C.uncons token of
            Just (marker, digits) | marker == sign, Just (n, remaining) <- C.readInt digits
              , n >= 0, B.null remaining -> Just n
            _ -> Nothing
          distance = case field "# branch.ab " of
            [] -> Just (0, 0)
            [value] | [ahead, behind] <- C.words value -> (,) <$> number '+' ahead <*> number '-' behind
            _ -> Nothing
          validOid oid = B.length oid `elem` [40, 64] && C.all isHexDigit oid
      in case (field "# branch.head ", field "# branch.oid ", distance) of
           ([branch], [oid], Just (ahead, behind))
             | not (B.null branch), validOid oid || oid == "(initial)" && branch /= "(detached)" && branch /= "HEAD"
             -> Right (branch, oid, behind, ahead, modified)
           _ -> Left "Git returned incomplete or invalid branch status"

internalFailure :: Charset -> String -> String -> Report
internalFailure charset label reason = Report label Failed text [] (map operationCause text) [] []
  where text = showText charset (pathBytes reason)

-- ---------------------------------------------------------------------------
-- Commit & Push

-- | Asks for a message, shows what would happen and does it only after a fresh yes. The confirmed plan is handed on
-- as a value; no text that is typed or stored anywhere else leads to 'publish'.
commitAndPush :: [FilePath] -> ConductorStateT (Maybe [FilePath])
commitAndPush candidates = do
  liftIO $ putStrLn "Message: "
  message <- liftIO getLine
  state <- get
  let notify :: [String] -> ConductorStateT (Maybe [FilePath])
      notify text = do
        put state { notice = Just (Notice text True) }
        return Nothing
  if not (usableMessage message) then notify ["Commit & Push cancelled: no message. Nothing was changed."]
    else if null candidates then notify ["Commit & Push: no repository is shown. Nothing was changed."]
    else do
      charset <- liftIO terminalCharset
      opened <- liftIO openGit
      case opened of
        Left trouble -> notify ("Commit & Push: Git cannot be used. Nothing was changed." : showText charset trouble)
        Right how -> do
          let names = identities charset (scanRoot state) candidates
          messageBytes <- liftIO $ asBytes message
          limit <- liftIO $ jobCap (options state)
          answer <- liftIO $ confirm how limit charset names messageBytes
          case answer of
            Nothing -> notify ["Commit & Push cancelled. Nothing was changed."]
            Just confirmed -> do
              carryOut charset how messageBytes names confirmed
              return (Just candidates)

carryOut :: Charset -> Git -> ByteString -> [(FilePath, String)] -> Confirmed -> ConductorStateT ()
carryOut charset how message names (Confirmed inclusion decisions) = do
  finished <- runWithProgress "Committing and pushing" (Map.keys plans) (stateOf . fst) $ \directory -> do
    captured <- newIORef []
    let report label command = modifyIORef' captured (commandReport charset label command :)
    outcome <- maybe (return (Broken "no plan")) (publishReporting report how inclusion message directory)
      (Map.lookup directory plans)
    diagnostics <- reverse <$> readIORef captured
    return (outcome, diagnostics)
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
  put state { outcomes = recordActions recorded (outcomes state), notice = Just (Notice report True) }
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
      NotPushed _ (PushFailed _) _ -> Just "Push"
      _ -> Nothing
    commandCauses = concatMap explanations (filter (\report -> Just (operation report) == stage) diagnostics)
    evidence = if null commandCauses then map operationCause reasons else commandCauses

-- ---------------------------------------------------------------------------
-- Main loop

process :: Choice -> ConductorStateT ()
process choice = do
  state <- get
  let shown = filterMap (repoMap state) (filters state)
      targets = Map.keys shown
  charset <- liftIO terminalCharset
  confirmed <- case choice of
    NoWork -> return Nothing
    Update -> return Nothing
    EditTags edit -> do
      updated <- liftIO $ case edit of
        AddTag name -> addTagFiltered name shown (repoMap state)
        RemoveTag name -> removeTagFiltered name shown (repoMap state)
        ClearTags -> clearTagsFiltered shown (repoMap state)
      put state { repoMap = updated }
      return Nothing
    Run action -> do
      result <- case action of
        Lazygit -> liftIO $ mapM (\path -> (,) path . Right <$> runRepoAction charset action path) targets
        _ -> runWithProgress (progressLabel action) targets reportState (runRepoAction charset action)
      let recorded = Map.fromList
            [(path, Just (either (internalFailure charset (actionName action)) id outcome)) | (path, outcome) <- result]
      put state { outcomes = recordActions recorded (outcomes state) }
      return Nothing
    CommitAndPush -> commitAndPush targets
  refresh charset (refreshTargets choice targets confirmed)
  redraw charset (choice /= NoWork) 0
  where
    progressLabel action = case action of
      Fetch -> "Fetching"
      Pull -> "Pulling"
      Switch _ -> "Switching"
      _ -> "Running"
    reportState report = case resultState report of
      Failed -> JobErr (operation report)
      SucceededWithWarning -> JobWarn
      Succeeded -> JobOk

refresh :: Charset -> [FilePath] -> ConductorStateT ()
refresh charset targets = do
  result <- runWithProgress "Refreshing" targets (either (JobErr . operation) (const JobOk)) (readRepoStatus charset)
  state <- get
  let (updated, reportsByPath) = foldr apply (repoMap state, Map.empty) result
      apply (path, item) (repos, recent) = case either (Left . internalFailure charset "Status") id item of
        Left problem -> (repos, Map.insert path (Just problem) recent)
        Right update -> (Map.adjust update path repos, Map.insert path Nothing recent)
  put state { repoMap = updated, outcomes = recordStatus reportsByPath (outcomes state) }

redraw :: Charset -> Bool -> Int -> ConductorStateT ()
redraw charset fresh page = do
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
      entries = reports (outcomes state)
      names = Map.fromList (identities charset (scanRoot state) (Map.keys allRepos))
      references = pathReferences allRepos
      (widths, captions, tableDetails) = tableLayout charset width allRepos marked
      duplicate = duplicateNames allRepos
      needsTableReference path = Map.findWithDefault 0 (getRepoName path) duplicate > 1
      rowLines = rows charset widths captions marked
      detailNotice = maybe [] noticeLines (notice state)
      phaseTitle entry = operation (latestReport entry)
        ++ (if earlier entry then " (earlier)" else "") ++ case resultState (latestReport entry) of
          Failed -> " | err"
          SucceededWithWarning -> " | warn"
          Succeeded -> ""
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
      expanded title (path, entry) = title path entry : map ("  " ++) full
        where
          report = latestReport entry
          full = if null (detail report) then visibleSummary report else detail report
      inOrder = sortOn (\(_, entry) -> (earlier entry, Down (resultState (latestReport entry)))) entries
      (attention, good) = partition ((/= Succeeded) . resultState . latestReport . snd) inOrder
      body = concatMap (expanded entryTitle) attention ++ detailNotice ++ concatMap (expanded entryTitle) good
      menu = lines mainOptions ++ [""]
      tightMenu = filter (not . null) menu
      tableHead = [header, "", tableHeader widths, ""]
      -- Printing the last newline advances the cursor to a further row.
      frameRoom = max 0 (height - 1)
      hasDetails = not (null tableDetails) || any (not . null . detail . latestReport . snd) entries
      detailsLink = "(D)etails"
      fullFrame = tableHead ++ rowLines ++ [""] ++ body ++ [detailsLink | hasDetails] ++ menu
      (dashboard, overflow)
        | fits width frameRoom fullFrame = (fullFrame, False)
        | otherwise =
            let compact (path, entry) =
                  let heading = compactTitle path entry
                      causes = explanations (latestReport entry)
                      ranked = case causes of
                        first : rest | causeSource first == OperationCause -> first : rankCauses rest
                        _ -> rankCauses causes
                      distinct = distinctCauses ranked
                      (row, remaining) = compactCauses width heading distinct
                  in (row, [(cause, associated path entry (labelCause cause)) | cause <- remaining])
                associated path entry fact =
                  let heading = compactTitle path entry
                      room = width - lineWidth heading - 3
                  in heading ++ " | " ++ clipLine (max 1 room) fact
                (current, older) = partition (not . earlier . snd) attention
                (currentRows, otherCauses) = unzip (map compact current)
                (noticeHead, publicationNotice) = case detailNotice of
                  "Commit & Push:" : _ -> ([], True)
                  first : _ -> ([clipLine width first], False)
                  [] -> ([], False)
                currentUnits = currentRows ++ noticeHead
                olderUnits = map (fst . compact) older
                facts field (path, entry) = map (associated path entry) (field (latestReport entry))
                extra (path, entry) =
                  let report = latestReport entry
                      shown = Set.fromList (summary report ++ captureWarnings report ++ outcomeFacts report)
                  in map (associated path entry) (filter (`Set.notMember` shown) (detail report))
                previews = if optionDebug (options state) then concatMap extra (current ++ good) else []
                (additional, supplemental) = partition ((< RepeatedLine) . importance . fst) (concat otherCauses)
                supporting = map snd additional ++ concatMap (facts captureWarnings) current ++ olderUnits
                metadata = map snd supplemental ++ concatMap (facts outcomeFacts) current ++ previews
                  ++ map (clipLine width) (concatMap brief good)
                orderedRows = sortOn (Down . settledResult . fst) (Map.toAscList marked)
                prioritized = map printRow orderedRows
                printRow (path, row) = getPrint charset widths (captions Map.! path) row
                tableCost = screenRows width prioritized
                firstRowCost = screenRows width (take 1 prioritized)
                markedCost = screenRows width (map printRow (takeWhile ((/= Succeeded) . settledResult . fst) orderedRows))
                noticeTitle = ["Commit & Push:" | publicationNotice]
                scope table =
                  ["Showing " ++ show (length table) ++ " of " ++ show (length rowLines)
                    ++ " selected repositories" | length table < length rowLines]
                layout heading gap footer =
                  let available = frameRoom - screenRows width (heading ++ gap ++ [detailsLink] ++ footer)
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
                        in (visibleTable, visibleReports)
                      (withoutScope, _) = place []
                      (table, displayed) = place (scope withoutScope)
                      score = ( length (filter (`elem` currentUnits) displayed)
                              , length (filter (`elem` olderUnits) displayed)
                              , publicationNotice && "Commit & Push:" `elem` displayed
                              , not (null displayed) )
                  in (score, heading ++ table ++ scope table ++ gap ++ displayed ++ [detailsLink] ++ footer)
                choose best smaller = if fst smaller > fst best then smaller else best
                spaced = layout tableHead [""] menu
                tighter = [ layout tableHead [""] tightMenu, layout tableHead [] tightMenu
                          , layout (filter (not . null) tableHead) [] tightMenu ]
            in (snd (List.foldl' choose spaced tighter), True)
      more = overflow || hasDetails
      referencedPaths = concatMap repositoryDetails tableDetails
      repositoryDetails path =
        let status = visible Map.! path
        in [ references Map.! path ++ " " ++ names Map.! path
           , "  Branch " ++ displayStatusText charset (statusBranch status)
           , "  Tag " ++ displayStatusText charset (statusTags status) ]
      detailBody = concatMap (wrap width) (detailNotice ++ concatMap (expanded referencedTitle) attention
        ++ concatMap (expanded referencedTitle) good
        ++ (if overflow then "Repositories" : map stripColors rowLines else [])
        ++ (if null referencedPaths then [] else "Repository paths" : referencedPaths))
      controls = "(N)ext, (P)revious, (D)ashboard"
      pageTitle n m = "Details " ++ show n ++ "/" ++ show m
      styledHead title = [header, "", title, ""]
      tightHead title = [header, title]
      styledFooter = ["", controls] ++ menu
      tightFooter = controls : tightMenu
      detailRoom heading footer = frameRoom - screenRows width (heading (pageTitle textLimit textLimit) ++ footer)
      textLimit = max 1 (length detailBody)
      (detailHeading, detailFooter)
        | detailRoom styledHead styledFooter > 0 = (styledHead, styledFooter)
        | detailRoom styledHead tightFooter > 0 = (styledHead, tightFooter)
        | otherwise = (tightHead, tightFooter)
      pageRoom = max 1 (detailRoom detailHeading detailFooter)
      lastPage = max 1 ((length detailBody + pageRoom - 1) `div` pageRoom)
      pageNumber = min lastPage page
      top
        | pageNumber > 0 = detailHeading (pageTitle pageNumber lastPage)
            ++ take pageRoom (drop ((pageNumber - 1) * pageRoom) detailBody)
            ++ detailFooter
        | otherwise = dashboard
  liftIO $ do
    putStr clearScreen
    if mode state == "normal" then mapM_ putStrLn top
      else mapM_ putStrLn (tableHead ++ rowLines)
    hFlush stdout
  getFeedback more pageNumber (mode state)
  where
    visibleSummary report = case summary report of
      [] -> ["Succeeded"]
      line : rest | "Exited with status " `isPrefixOf` line && not (null rest) -> rest ++ [line]
      lines' -> lines'
    fits width = withinRoom
      where
        withinRoom room _ | room < 0 = False
        withinRoom _ [] = True
        withinRoom room (line : more) =
          withinRoom (room - screenRows width [line]) more
    screenRows width = sum . map (length . wrap width . stripColors)
    fitLines _ remaining _ | remaining <= 0 = []
    fitLines _ _ [] = []
    fitLines width remaining (line : rest)
      | used <= remaining = line : fitLines width (remaining - used) rest
      | otherwise = []
      where used = length (wrap width (stripColors line))

    getFeedback :: Bool -> Int -> String -> ConductorStateT ()
    getFeedback _ _ "fName" = do
      conductorState <- get
      let currentFilters = filters conductorState
      liftIO $ putStrLn ("\nName: " ++ filterName currentFilters)
      userAction <- liftIO getSingleChar
      case userAction of
        char | isEnter char -> do
          put conductorState { mode = "normal" }
          process NoWork
        '\DEL' -> do
          put conductorState { filters = currentFilters { filterName = safeInit (filterName currentFilters) } }
          process NoWork
        '\BS'  -> do
          put conductorState { filters = currentFilters { filterName = safeInit (filterName currentFilters) } }
          process NoWork
        _ -> do
          put conductorState { filters = currentFilters { filterName = filterName currentFilters ++ [userAction] } }
          process NoWork
    getFeedback _ _ "fBranch" = do
      conductorState <- get
      let currentFilters = filters conductorState
      liftIO $ putStrLn ("\nBranch: " ++ filterBranch currentFilters)
      userAction <- liftIO getSingleChar
      case userAction of
        char | isEnter char -> do
          put conductorState { mode = "normal" }
          process NoWork
        '\DEL' -> do
          put conductorState { filters = currentFilters { filterBranch = safeInit (filterBranch currentFilters) } }
          process NoWork
        '\BS'  -> do
          put conductorState { filters = currentFilters { filterBranch = safeInit (filterBranch currentFilters) } }
          process NoWork
        _ -> do
          put conductorState { filters = currentFilters { filterBranch = filterBranch currentFilters ++ [userAction] } }
          process NoWork
    getFeedback _ _ "fTag" = do
      conductorState <- get
      let currentFilters = filters conductorState
      liftIO $ putStrLn ("\nTag: " ++ filterTag currentFilters)
      userAction <- liftIO getSingleChar
      case userAction of
        char | isEnter char -> do
          put conductorState { mode = "normal" }
          process NoWork
        '\DEL' -> do
          put conductorState { filters = currentFilters { filterTag = safeInit (filterTag currentFilters) } }
          process NoWork
        '\BS'  -> do
          put conductorState { filters = currentFilters { filterTag = safeInit (filterTag currentFilters) } }
          process NoWork
        _ -> do
          put conductorState { filters = currentFilters { filterTag = filterTag currentFilters ++ [userAction] } }
          process NoWork
    getFeedback more pageNumber _ = do
      shown <- notice <$> get
      userAction <- liftIO $ if fresh || maybe False noticeFreshKey shown
        then getFreshKey >>= maybe (ioError (mkIOError eofErrorType "the main menu" Nothing Nothing)) return
        else getSingleChar
      if userAction == 'd' && (pageNumber > 0 || more)
        then redraw charset False (if pageNumber > 0 then 0 else 1)
        else case userAction of
          'n' | pageNumber > 0 -> redraw charset False (pageNumber + 1)
          'p' | pageNumber > 0 -> redraw charset False (max 1 (pageNumber - 1))
          _ -> mainKey userAction

    mainKey userAction = do
      state <- (\current -> current { notice = Nothing }) <$> get
      put state
      let currentFilters = filters state
      case userAction of
        'f' -> do
          liftIO $ putStrLn filterOptions
          key <- liftIO getSingleChar
          case key of
            'a' -> put state { filters = RepoFilters False mempty mempty mempty }
            'd' -> put state { filters = currentFilters { filterDirty = not (filterDirty currentFilters) } }
            'n' -> put state { mode = "fName" }
            'b' -> put state { mode = "fBranch" }
            't' -> put state { mode = "fTag" }
            _ -> return ()
          process NoWork
        'a' -> do
          liftIO $ putStrLn actionOptions
          key <- liftIO getSingleChar
          choice <- case actionSelection key of
            Chosen chosen -> return chosen
            EnterBranch -> do
              liftIO $ putStrLn "Branch: "
              Run . Switch <$> liftIO getLine
            EnterManual -> do
              liftIO $ putStrLn "Manual runs without terminal input. Use a shell or lazygit for interactive work."
              liftIO $ putStrLn "Output can contain sensitive data. Command:"
              manualChoice <$> liftIO getLine
          process choice
        'u' -> process Update
        't' -> do
          liftIO $ putStrLn "(A)dd, (R)emove, (C)lear"
          key <- liftIO getSingleChar
          choice <- case key of
            'a' -> tagInput AddTag
            'r' -> tagInput RemoveTag
            'c' -> return (EditTags ClearTags)
            _ -> return NoWork
          process choice
        'q' -> liftIO $ putStrLn goodbye
        _ -> process NoWork

    tagInput edit = do
      liftIO $ putStrLn "Tag:"
      EditTags . edit <$> liftIO getLine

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

-- | Conservative cell widths for viewport budgeting. ANSI colors in table rows
-- are accounted for separately, while command output has already been escaped.
wrap :: Int -> String -> [String]
wrap width = split
  where
    split text = let (line, rest) = go 0 text
                 in line : if null rest then [] else split rest
    go _ [] = ([], [])
    go used text@(char : rest)
      | used > 0 && used + cells > width = ([], text)
      | otherwise = let (before, after) = go (used + cells) rest in (char : before, after)
      where cells = cellWidth char

stripColors :: String -> String
stripColors ('\ESC' : '[' : rest) = stripColors (drop 1 (dropWhile (/= 'm') rest))
stripColors (char : rest) = char : stripColors rest
stripColors [] = []
