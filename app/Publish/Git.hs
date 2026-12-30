{-# LANGUAGE OverloadedStrings #-}

-- | The Git calls of Commit & Push.
module Publish.Git
  ( Git, NoGit(..), openGit, openGitIn, openScoped, acquire, exclusions, watchScope, withOperands, forAction, forStore, contacting, guardedBy, beforeMutation, forPlan, forObservation, inByteLocale, gitCommand
  , succeeded, complaint, readbackComplaint, git, gitAction, machineResponse, silentReply
  , asking, askingAs, askingValidatedAs, askingIfAnyAs, askingConfig, askingConfigValidated, validationContext, line, asBytes
  , observe, readAddresses
  , Marker, referenceMarkers, fileMarkers, markerFile, fileName, environmentOf, withVariable
  ) where

import Control.Exception (evaluate)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (toLower)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Exclusions as X
import qualified GitDirectory
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import FileNames (argument, asBytes, fileName)
import System.Directory (doesFileExist)
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Process (CreateProcess(..), proc)
import Capture
import qualified GitPolicy as Policy
import OS (Presence(..), pathPresence, sameDirectory)
import Publish.Decide
import Publish.Model
import Publish.Parse
import Publish.Text (pathBytes)

-- | The same executable and environment throughout Commit & Push. The
-- diagnostic context belongs only to the repository whose plan was confirmed.
data Git = Git
  { executable :: FilePath
  , variables :: Policy.Environment
  , original :: Policy.Environment
  , protectedAddresses :: [Address]
  , exclusions :: X.Rules
  , denied :: IO ()
  , checkOwner :: IO (Either Trouble ())
  , checkWrite :: IO (Either Trouble ())
  }

-- Git can decline to answer a secondary settings query. A scope veto
-- instead refuses the entire job, even for an inactive submodule.
watchScope :: Git -> (Git -> IO a) -> IO (Either Trouble a)
watchScope how action = do
  blocked <- newIORef False
  answer <- action how { denied = writeIORef blocked True }
  veto <- readIORef blocked
  return (if veto then Left (C.pack X.refusal) else Right answer)

-- Attach the exact paths before their quoting or NUL framing. This
-- permission composes with the selected owner, inside the launch lock.
withOperands :: X.LinkUse -> FilePath -> [Path] -> Git -> Git
withOperands use directory paths how
  | not (X.active (exclusions how)) = how
  | otherwise = how { checkOwner = runExceptT $ do
      ExceptT (checkOwner how)
      mapM_ check paths }
  where
    check bytes = do
      name <- liftIO (fileName bytes) >>= maybe (throwError "Cannot check discovery exclusions") return
      ExceptT (first C.pack <$> X.permitFile (exclusions how) use (directory </> name))

guardedBy :: IO (Either Trouble ()) -> Git -> Git
guardedBy guard how = how { checkOwner = guard }

-- Local evidence must still hold after the last potentially slow query.
-- Compose these checks without changing the owner for machine replies.
beforeMutation :: IO (Either Trouble ()) -> Git -> Git
beforeMutation check how = how { checkWrite = check >>= either (return . Left) (const (checkWrite how)) }

-- Query effective settings without displaying their raw values, even if a
-- query is truncated or the command itself fails.
forAction :: Git -> FilePath -> IO (Either Trouble Git)
forAction how directory = do
  local <- forObservation how >>= inByteLocale
  answer <- askingConfigValidated OpaqueFacts local directory
    ["--null","--get-regexp",Policy.settingPattern] Nothing (Right . Just)
  case either (const (Left "Cannot verify Git transport settings")) (Policy.policy (original how)) answer of
    Left trouble -> return (Left trouble)
    Right (useSSH, addresses) -> do
      ready <- materialized (Policy.acting useSSH (variables how))
      return (Right how { variables = ready, protectedAddresses = protectedAddresses how ++ addresses })

-- | The question of 'forAction' about another repository that the job makes Git contact, answered from its settings.
forStore :: Git -> [(ByteString, Maybe ByteString)] -> Either Trouble (Bool, [Address])
forStore how = Policy.judge (original how) . filter (Policy.concerns . fst)

-- | The same permission for a job in which Git contacts further repositories. What 'forAction' put into the environment
-- would replace a command that one of them has in its settings. So it stays only if it suits all of them.
contacting :: Bool -> [Address] -> Git -> IO Git
contacting suitsAll addresses how = do
  ready <- materialized [variable | variable@(name, _) <- variables how, suitsAll || name /= "GIT_SSH_COMMAND" || isJust (lookup name (original how))]
  return how { variables = ready, protectedAddresses = addresses ++ protectedAddresses how }

forPlan :: Git -> Plan -> Git
forPlan how plan = how { protectedAddresses = planAddresses plan ++ protectedAddresses how }

-- | For looking only: no lock that Git could do without, so no index is rewritten, and no transport, so nothing is
-- fetched, not even an object that a partial clone lacks. The empty list of protocols holds that for a Git that does not
-- know the switch for lazy fetches. The processes that Git starts for submodules inherit all of it.
--
-- This is an action, to be run once before work is spread over several threads: like the acquisition it leaves nothing
-- to be computed later. Jobs that were the first to need a shared environment, all at once, have waited for each other
-- without end.
forObservation :: Git -> IO Git
forObservation how = do
  settled <- materialized (restrictions ++ filter ((`notElem` map fst restrictions) . fst) (variables how))
  return $! how { variables = settled }
  where
    restrictions = [("GIT_OPTIONAL_LOCKS", "0"), ("GIT_ALLOW_PROTOCOL", ""), ("GIT_NO_LAZY_FETCH", "1"), ("GIT_TERMINAL_PROMPT", "0")]

-- | The same Git in a locale in which every byte is a character. Git matches patterns by the characters of the locale, so
-- in UTF-8 no pattern matches a name with a byte that is none. For questions with a pattern only: in another locale the
-- programs that Git starts could answer differently. An action for the same reason as 'forObservation'.
inByteLocale :: Git -> IO Git
inByteLocale how = do
  settled <- materialized (("LC_ALL", "C") : filter ((/= "LC_ALL") . fst) (variables how))
  return $! how { variables = settled }

-- | The variables with every character of them computed.
materialized :: [(String, String)] -> IO [(String, String)]
materialized pairs = pairs <$ evaluate (foldr forceVariable () pairs)
  where forceVariable (name, value) rest = foldr seq (foldr seq rest value) name

-- | What this Git sees in its environment.
environmentOf :: Git -> String -> Maybe String
environmentOf how name = lookup name (variables how)

-- | The same Git with one variable set differently.
withVariable :: String -> String -> Git -> Git
withVariable name value how = how { variables = (name, value) : filter ((/= name) . fst) (variables how) }

-- | Git in a directory, with the environment of this acquisition.
gitCommand :: Git -> FilePath -> [String] -> CreateProcess
gitCommand how directory arguments =
  (proc (executable how) arguments) { cwd = Just directory, env = Just (variables how) }

succeeded :: CommandResult -> Bool
succeeded (Exited ExitSuccess _) = True
succeeded _                     = False

-- | Query-specific exit codes speak only when the feed and machine reply
-- settled. A bounded diagnostic summary is never used as a machine answer.
machineResponse :: CommandResult -> Either Trouble (ExitCode, ByteString)
machineResponse = machineResponseAs OpaqueFacts

machineResponseAs :: MachineFormat -> CommandResult -> Either Trouble (ExitCode, ByteString)
machineResponseAs format result = case result of
  Exited code captured
    | Fed <- inputStatus captured
    , Just bytes <- completeStdout captured
    , Complete <- streamEnd (capturedErr captured) -> Right (code, bytes)
  _ -> Left (machineComplaint format result)

-- Call only after confirming complete input and output settlement.
silentReply :: CommandResult -> Bool
silentReply (Exited _ captured) = not (streamHadBytes (capturedOut captured) || streamHadBytes (capturedErr captured))
silentReply _ = False

-- | Masked, bounded text for the operator. Keep both streams when both spoke.
complaint :: CommandResult -> Trouble
complaint = describeFailure False

machineComplaint :: MachineFormat -> CommandResult -> Trouble
machineComplaint format = complaint . machineFailureDiagnostics format

readbackComplaint :: MachineFormat -> CommandResult -> Trouble
readbackComplaint format = describeFailure True . machineFailureDiagnostics format

describeFailure :: Bool -> CommandResult -> Trouble
describeFailure _ (LaunchFailed reason) = pathBytes reason
describeFailure _ (NoProgram reason) = "Git did not start: " <> pathBytes reason
describeFailure labelSingle (Exited code captured) = fromMaybe status (diagnosticText labelSingle captured) <> suffix
  where
    status = case code of
      ExitSuccess -> "Git reported success"
      ExitFailure n -> "Git ended with status " <> C.pack (show n) <> " and said nothing"
    suffix = case inputStatus captured of
      FeedIncomplete -> "\nGit's input feed did not finish"
      FeedFailed why -> "\nGit's input feed failed: " <> pathBytes why
      _ -> ""

-- A settled but malformed success provides no trustworthy stdout diagnosis.
-- Keep the protocol reason and independent stderr/capture information.
validationContext :: CommandResult -> Trouble -> Trouble
validationContext = queryContext OpaqueFacts

queryContext :: MachineFormat -> CommandResult -> Trouble -> Trouble
queryContext format result reason = case machineFailureDiagnostics format result of
  Exited _ captured -> maybe reason (\text -> reason <> "\n" <> text) (diagnosticText True captured)
  _ -> reason

diagnosticText :: Bool -> Captured -> Maybe Trouble
diagnosticText labelSingle captured =
  case filter (not . B.null . snd) [("stdout", shown (capturedOut captured)), ("stderr", shown (capturedErr captured))] of
    [] -> Nothing
    [(_, text)] | not labelSingle -> Just text
    streams -> Just (C.intercalate "\n" [label <> " | " <> text | (label, text) <- streams])
  where
    shown stream = C.strip $ C.intercalate "\n"
      (ordered ++ notices)
      where
        pieces = streamDisplayPieces stream
        extra = [sampleText sample | streamTruncated stream, sample <- streamExtraSamples stream]
        ordered = case pieces of
          [front, back] | streamTruncated stream -> front : extra ++ [back]
          _ -> pieces ++ extra
        notices = ["output truncated" | streamTruncated stream] ++ case streamEnd stream of
          Complete -> []
          PipeStillOpen -> ["capture incomplete: pipe still open after exit"]
          ReadFailed why -> ["capture incomplete: " <> pathBytes why]

-- | The environment for every Git process of a Commit & Push. Variables with which Git selects a repository are left
-- out, so that each command works on the repository it is started in; Git itself names them, and the known ones go
-- even if it does not. The ones that carry configuration stay.
openGit :: IO (Either Trouble Git)
openGit = first noGitReason <$> openScoped X.none

-- | The Git that the user's PATH leads to. There is no other.
openScoped :: X.Rules -> IO (Either NoGit Git)
openScoped rules = getEnvironment >>= acquire rules "git"

openGitIn :: FilePath -> [(String, String)] -> IO (Either Trouble Git)
openGitIn name inherited = first noGitReason <$> acquire X.none name inherited

-- | Why there is no Git to work with. If Git itself is the reason, it is the same for every repository, and there is
-- something to say about whose Git it is.
data NoGit = NoGit { noGitReason :: Trouble, aboutGit :: Maybe Trouble }

acquire :: X.Rules -> FilePath -> Policy.Environment -> IO (Either NoGit Git)
acquire rules program inherited = do
  -- Inventory is itself a launch. Do not select an inherited store even
  -- for this first question. Still validate Git's complete list below.
  let applicable (name,_) = not (X.active rules) || notElem name knownToSelect
  safe <- materialized (filter applicable (Policy.protected inherited))
  let initial = Git program safe inherited [] rules (return ()) (return (Right ())) (return (Right ()))
  reply <- git initial "." ["rev-parse", "--local-env-vars"]
  let result = case machineResponseAs RefLines reply of
        Right (ExitSuccess, text) -> first (validationContext reply) (parseVariableNames text)
        _ -> Left (machineComplaint RefLines reply)
  case result of
    Left trouble -> return $ Left $ case reply of
      LaunchFailed _ -> NoGit (if X.active rules then trouble <> ". Start in an allowed directory." else trouble) Nothing
      NoProgram _ -> NoGit (trouble <> ". " <> check) (Just whose)
      Exited _ _ -> NoGit (trouble <> "\n" <> check) (Just whose)
    Right names -> do
      -- Materialize the machine reply and its selected environment at this
      -- acquisition. Parallel candidates and later previews share the result.
      inventory <- evaluate names
      prepared <- materialized [variable | variable@(name, _) <- safe, name `notElem` selecting inventory]
      return (Right initial { variables = prepared })
  where
    check = "Check git --version."
    whose = "RepoConductor uses the git on your PATH. It is installed separately."
    selecting names = filter (`notElem` carryConfiguration) (map C.unpack names) ++ knownToSelect
    knownToSelect =
      [ "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_OBJECT_DIRECTORY", "GIT_DIR", "GIT_WORK_TREE", "GIT_IMPLICIT_WORK_TREE", "GIT_GRAFT_FILE"
      , "GIT_INDEX_FILE", "GIT_NO_REPLACE_OBJECTS", "GIT_REPLACE_REF_BASE", "GIT_PREFIX", "GIT_SHALLOW_FILE", "GIT_COMMON_DIR" ]
    carryConfiguration = ["GIT_CONFIG", "GIT_CONFIG_PARAMETERS", "GIT_CONFIG_COUNT"]

git :: Git -> FilePath -> [ByteString] -> IO CommandResult
git how directory arguments = runGit how directory arguments "" MachineStdout

-- | Mutations need independent exit, input settlement and diagnostics, without
-- retaining an unbounded copy of what a hook or remote wrote.
gitAction :: Git -> FilePath -> [ByteString] -> ByteString -> IO CommandResult
gitAction how directory arguments input = runGit how directory arguments input Diagnostics

runGit :: Git -> FilePath -> [ByteString] -> ByteString -> StdoutMode -> IO CommandResult
runGit how directory arguments input mode = do
  words' <- mapM argument arguments
  case sequence words' of
    Nothing -> return (LaunchFailed "a name cannot be passed to Git exactly in this locale")
    Just strings -> do
      let preflight = case mode of
            MachineStdout -> return (Right ())
            Diagnostics -> checkWrite how
          -- Keep scope separate from replaceable ownership callbacks.
          -- This runs under the launch lock and never starts another Git.
          check = do
            owner <- checkOwner how
            case owner of
              Left why -> return (Left why)
              Right () -> do
                result <- GitDirectory.allowed (exclusions how) directory (environmentOf how "GIT_DIR")
                either (const (denied how)) (const (return ())) result
                return result
          permitted = fmap (first C.unpack) $ runExceptT $ do
            ExceptT preflight
            ExceptT check
      result <- captureStaged unstaged { permission = permitted } (protectedAddresses how) (Feed input) mode (gitCommand how directory strings)
      -- A mutation's own receipt must survive a later ownership failure.
      case mode of
        Diagnostics -> return result
        MachineStdout -> either (LaunchFailed . C.unpack) (const result) <$> check

-- ---------------------------------------------------------------------------
-- Observing a repository

-- | Reads a repository's state from Git. None of these calls writes to the repository, its index file included:
-- @status@ may not take optional locks, and the comparison with HEAD may not refresh the index.
observe :: Git -> FilePath -> IO Facts
observe acquired directory = do
  how <- forObservation acquired
  places <- askingAs AbsolutePathReply how directory ["rev-parse", "--show-toplevel"]
  place <- case places of
    Left trouble -> return (Left trouble)
    Right root   -> located (line root)
  case place of
    Right AtCandidate -> observeHere how directory
    _ -> return (nothingRead { factPlace = place })
  where
    located root = fileName root >>= \name -> case name of
      Nothing   -> return (Left "the repository's location cannot be handled exactly in this locale")
      Just path -> do
        permission' <- X.permit (exclusions acquired) path
        case permission' of
          Left why -> return (Left (C.pack why))
          Right () -> either (Left . C.pack) (\same -> Right (if same then AtCandidate else Elsewhere root)) <$> sameDirectory directory path

-- | Facts of which nothing is known. A decision that needs one of them refuses.
nothingRead :: Facts
nothingRead = Facts none none none none none none none none none none none
  where
    none :: Either Trouble a
    none = Left "not read"

observeHere :: Git -> FilePath -> IO Facts
observeHere how directory = do
  operations <- readOperations how directory
  branch <- git how directory ["symbolic-ref", "--quiet", "HEAD"]
  status <- askingValidatedAs PathReadback how directory
    [ "--no-optional-locks", "status", "--porcelain=v2", "-z", "--branch", "--ahead-behind", "--no-renames"
    , "--untracked-files=all", "--ignore-submodules=dirty" ] parseStatus
  let headState = readHead branch =<< status
      base = nothingRead
        { factPlace = Right AtCandidate, factOperations = operations, factHead = headState
        , factUnmerged = statusUnmerged <$> status }
  case (headState, status) of
    (Right (OnBranch ref commit), Right current) -> do
      (upstream, route) <- readUpstream how directory ref commit
      addresses <- case upstream of
        Right RemoteUpstream { remoteName = remote } -> readAddresses how directory remote
        _ -> return (Left "not read")
      changes <- readChanges how directory current
      return base
        { factUpstream = upstream, factRoute = route, factAddresses = addresses
        , factDistance = maybe (Left "git status: no ahead and behind counts") Right (statusDistance current)
        , factChanges = fst <$> changes
        , factSkippedSubmodules = snd <$> changes
        , factUntracked = Right (untrackedParts current) }
    _ -> return base

readHead :: CommandResult -> Status -> Either Trouble Head
readHead branch status = do
  (code, ref) <- machineResponseAs RefLines branch
  case code of
    ExitFailure 1 -> Right Detached
    ExitSuccess
      | statusCommit status == "(initial)" -> Right (Unborn (line ref))
      | B.null (statusCommit status)       -> Left "git status: no commit"
      | otherwise                          -> Right (OnBranch (line ref) (statusCommit status))
    _ -> Left (machineComplaint RefLines branch)

-- | Operations are looked for where Git keeps them for this very working tree. Some of the markers are references,
-- which a repository may store elsewhere than in files, so Git is asked for those as well.
readOperations :: Git -> FilePath -> IO (Either Trouble [InProgress])
readOperations how directory = do
  answer <- askingValidatedAs OpaqueFacts how directory
    ("rev-parse" : concat [["--git-path", marker] | (marker, _) <- markers]) locateMarkers
  references <- mapM resolves referenceMarkers
  case answer of
    Left trouble -> return (Left trouble)
    Right paths -> do
      found <- mapM (uncurry (markerFile how directory)) (zip markers paths)
      return (merge <$> sequence found <*> sequence references)
  where
    locateMarkers text
      | length paths == length markers = Right paths
      | otherwise = Left "the location of the Git directory cannot be read exactly"
      where paths = C.lines text
    markers = referenceMarkers ++ fileMarkers
    merge paths references = Set.toAscList (Set.fromList (concat (paths ++ references)))

    -- A branch may be called MERGE_HEAD, too: then Git resolves the name to that branch.
    resolves (marker, operation) = do
      result <- git how directory ["rev-parse", "--verify", "--quiet", "--symbolic-full-name", marker]
      let failed = "Git could not read operation state for " <> marker
      return $ case machineResponseAs RefLines result of
        Right (ExitSuccess, text) -> case B.stripSuffix "\n" text of
          Just name | name == marker -> Right [InProgress operation marker]
                    | validFullRef name -> Right []
          _ -> Left (validationContext result (failed <> ": expected a single reference name"))
        Right (ExitFailure 1, _)
          | silentReply result -> Right []
          | otherwise -> Left (queryContext RefLines result (failed <> ": exit status 1 with output"))
        Right _ -> Left (failed <> ": " <> machineComplaint RefLines result)
        Left trouble -> Left (failed <> ": " <> trouble)

-- | What Git leaves in a working tree's own Git directory while an operation is unfinished.
type Marker = (ByteString, Operation)

-- | The first are references as well, and the second are files or directories only.
referenceMarkers, fileMarkers :: [Marker]
referenceMarkers = [("MERGE_HEAD", Merge), ("CHERRY_PICK_HEAD", CherryPick), ("REVERT_HEAD", Revert)]
fileMarkers =
  [("rebase-merge", Rebase), ("rebase-apply", RebaseOrApplyPatches), ("sequencer", Sequence), ("BISECT_LOG", Bisect)]

-- | Looks for a marker at its path, which Git may give relative to the directory.
markerFile :: Git -> FilePath -> Marker -> ByteString -> IO (Either Trouble [InProgress])
markerFile how directory (marker, operation) path = do
  there <- exists path
  case there of
    Right True | operation == RebaseOrApplyPatches -> do
      applying <- exists (path <> "/applying")
      rebasing <- exists (path <> "/rebasing")
      return $ case (applying, rebasing) of
        (Right True, Right False) -> found ApplyPatches
        (Right False, Right True) -> found Rebase
        (Left why, _) | X.active (exclusions how) -> Left why
        (_, Left why) | X.active (exclusions how) -> Left why
        _ -> found RebaseOrApplyPatches
    _ -> return ((\is -> [InProgress operation marker | is]) <$> there)
  where
    found kind = Right [InProgress kind marker]
    exists place = fileName place >>= \name -> case name of
      Nothing     -> return (Left "the location of the Git directory cannot be handled exactly in this locale")
      Just string -> do
        let file = directory </> string
        checked <- X.permitFile (exclusions how) X.FollowLink file
        case checked of
          Left why -> return (Left (C.pack why))
          Right () -> do
            presence <- pathPresence file
            return $ case presence of
              Present        -> Right True
              Absent         -> Right False
              Unknown reason -> Left (C.pack reason)

readUpstream :: Git -> FilePath -> Ref -> CommitId -> IO (Either Trouble Upstream, Either Trouble Route)
readUpstream how directory branch commit = do
  answer <- askingValidatedAs RefLines how directory
    [ "for-each-ref"
    , "--format=%(refname)%00%(objectname)%00%(upstream)%00%(upstream:remotename)%00%(upstream:remoteref)%00%(push)%00%(push:remotename)"
    , branch ] findBranch
  case answer of
    Left trouble -> return (Left trouble, Left trouble)
    Right (points, tracking, remote, target, push, pushRemote)
        | points /= commit -> both "the branch moved while it was being read"
        | B.null tracking  -> return (Right NoUpstream, Left "not read")
        | remote == "."    -> return (Right (LocalUpstream tracking), Left "not read")
        | not ("refs/heads/" `B.isPrefixOf` target) -> return (Right NoUpstream, Left "not read")
        | otherwise -> do
            theirs <- git how directory ["rev-parse", "--verify", "--quiet", tracking <> "^{commit}"]
            let upstream = do
                  (code, verifiedRef) <- machineResponseAs ObjectLines theirs
                  case code of
                    ExitSuccess   -> Right (RemoteUpstream tracking (line verifiedRef) remote target)
                    ExitFailure 1 -> Right (GoneUpstream tracking)
                    _             -> Left (machineComplaint ObjectLines theirs)
            mirror <- askingConfigValidated RefLines how directory ["--type=bool", "--get", "remote." <> remote <> ".mirror"] False boolean
            return (upstream, Route push pushRemote <$> mirror)
  where
    both trouble = return (Left trouble, Left trouble)
    findBranch text = case [fields | record <- C.lines text, fields@(name : _) <- [B.split 0 record], name == branch] of
      [[_, points, tracking, remote, target, push, pushRemote]] -> Right (points, tracking, remote, target, push, pushRemote)
      _ -> Left "git for-each-ref: unexpected answer for the branch"
    boolean text = case text of
      "false\n" -> Right False
      "true\n" -> Right True
      _ -> Left "Git config returned an invalid mirror setting"

-- | The addresses Git itself would use for the remote.
readAddresses :: Git -> FilePath -> ByteString -> IO (Either Trouble Addresses)
readAddresses how directory remote = do
  fetch <- askingValidatedAs OpaqueFacts how directory ["remote", "get-url", "--", remote] firstAddress
  push <- askingValidatedAs OpaqueFacts how directory ["remote", "get-url", "--push", "--all", "--", remote] addresses
  return (Addresses <$> fetch <*> push)
  where
    complete text = "\n" `B.isSuffixOf` text && not (B.elem 0 text)
    firstAddress text = case C.lines text of
      [address] | complete text && not (B.null address) -> Right address
      _ -> Left "git remote get-url: no address"
    addresses text = case C.lines text of
      results@(_ : _) | complete text && all (not . B.null) results -> Right results
      _ -> Left "git remote get-url: no address"

readChanges :: Git -> FilePath -> Status -> IO (Either Trouble ([Change], [LeftOut]))
readChanges how directory status = do
  answer <- comparison
  case answer of
    Left trouble -> return (Left trouble)
    Right (raw, listing) -> do
      let open = openQuestions status listing
      unchanged <- sameContent open
      (further, ignored) <- ignoredSubmodules how directory status
      -- What was asked since then took time. The comparison has to be the last look at the files.
      latest <- if null open && not further then return (Right raw) else fmap fst <$> comparison
      return $ do
        again <- latest
        if again == raw then Right () else Left "the working tree changed while it was being read"
        (\same skip -> commitChanges same skip status listing) <$> unchanged <*> ignored
  where
    comparison = askingValidatedAs PathReadback how directory
      [ "-c", "diff.autoRefreshIndex=false", "diff", "--raw", "--numstat", "-z", "--no-abbrev", "--no-renames"
      , "--no-ext-diff", "--no-textconv", "--no-color", "--ignore-submodules=dirty", "HEAD", "--" ]
      (\raw -> (,) raw <$> parseChanges raw)
    sameContent [] = return (Right Set.empty)
    sameContent open = do
      let checking = withOperands X.FollowLink directory (map fst open) how
      result <- runGit checking directory ["hash-object", "--stdin-paths"]
        (C.unlines (map (quotedPath . fst) open)) MachineStdout
      return $ do
        (code, text) <- machineResponseAs ObjectLines result
        let objects = C.lines text
        if code /= ExitSuccess then Left (machineComplaint ObjectLines result)
          else if length objects == length open && all validObjectId objects
            then Right (Set.fromList [path | ((path, old), new) <- zip open objects, old == new])
            else Left (validationContext result "Git hash-object returned invalid object IDs")

-- | The changed submodules whose new commits @git commit -a@ passes over: those with @ignore = all@ in
-- @.gitmodules@, and all of them with @diff.ignoreSubmodules = all@. The same setting for a submodule in the
-- repository's own configuration does not have that effect. Says first whether Git had to be asked.
ignoredSubmodules :: Git -> FilePath -> Status -> IO (Bool, Either Trouble (Set.Set Path))
ignoredSubmodules how directory status
  | null moved = return (False, Right Set.empty)
  | otherwise = do
      everywhere <- askingConfig how directory ["--get", "diff.ignoreSubmodules"]
      let file = directory </> ".gitmodules"
      checked <- X.permitFile (exclusions how) X.FollowLink file
      perModule <- case checked of
        Left why -> return (Left (C.pack why))
        Right () -> do
          described <- doesFileExist file
          if described then askingConfigValidated ConfigRecords (withOperands X.FollowLink directory [".gitmodules"] how) directory
            ["-z", "--file", ".gitmodules", "--get-regexp", "^submodule\\..*\\.(path|ignore)$"] [] parseConfigRecords
          else return (Right [])
      return $ (,) True $ do
        setting <- everywhere
        modules <- perModule
        return . Set.fromList $ if isAll (line setting) then moved else filter (`elem` ignoredIn modules) moved
  where
    moved = [path | (path, entry) <- Map.toList (statusEntries status), isSubmodule entry, inWorktree entry /= '.']
    isAll = (== "all") . C.map toLower
    ignoredIn modules =
      let values suffix = Map.fromList [(name, value) | (key, Just value) <- modules, Just name <- [B.stripSuffix suffix key]]
          ignoring = Map.filter isAll (values ".ignore")
      in Map.elems (Map.intersection (values ".path") ignoring)

asking :: Git -> FilePath -> [ByteString] -> IO (Either Trouble ByteString)
asking = askingAs OpaqueFacts

askingAs :: MachineFormat -> Git -> FilePath -> [ByteString] -> IO (Either Trouble ByteString)
askingAs format how directory arguments = askingValidatedAs format how directory arguments Right

askingValidatedAs :: MachineFormat -> Git -> FilePath -> [ByteString]
                  -> (ByteString -> Either Trouble a) -> IO (Either Trouble a)
askingValidatedAs format how directory arguments validate = do
  reply <- queryReply format Nothing how directory arguments
  return $ reply >>= \(result, raw) -> first (validationContext result) (validate raw)

-- | For questions that Git answers with status 1 and silence when there is nothing to say.
askingIfAnyAs :: MachineFormat -> Git -> FilePath -> [ByteString] -> IO (Either Trouble ByteString)
askingIfAnyAs format how directory arguments = fmap (fmap snd) (queryReply format (Just "") how directory arguments)

queryReply :: MachineFormat -> Maybe ByteString -> Git -> FilePath -> [ByteString]
           -> IO (Either Trouble (CommandResult, ByteString))
queryReply format absent how directory arguments = do
  result <- git how directory arguments
  return $ case machineResponseAs format result of
    Right (ExitSuccess, text) -> Right (result, text)
    Right (ExitFailure 1, _) | Just empty <- absent -> Right (result, empty)
    _ -> Left (queryFailure format arguments result)

queryFailure :: MachineFormat -> [ByteString] -> CommandResult -> Trouble
queryFailure OpaqueFacts arguments result =
  let operation = case arguments of
        "remote" : "get-url" : _ -> "git remote get-url"
        "rev-parse" : "--git-path" : _ -> "git rev-parse --git-path"
        "config" : _ -> "git config"
        _ -> "Git query"
      condition = case result of
        LaunchFailed _ -> " gave no usable answer"
        NoProgram _ -> " gave no usable answer"
        Exited ExitSuccess _ -> " returned an incomplete reply"
        Exited (ExitFailure code) _ -> " exited with status " <> C.pack (show code)
  in operation <> condition <> ": " <> machineComplaint OpaqueFacts result
queryFailure format _ result = machineComplaint format result

-- | What the configuration says, as the commit and the push will see it. @git config@ alone obeys @GIT_CONFIG@ and
-- would answer from the file it names, so that variable is kept from it.
askingConfig :: Git -> FilePath -> [ByteString] -> IO (Either Trouble ByteString)
askingConfig how directory arguments = askingConfigValidated OpaqueFacts how directory arguments "" Right

askingConfigValidated :: MachineFormat -> Git -> FilePath -> [ByteString]
                      -> a -> (ByteString -> Either Trouble a) -> IO (Either Trouble a)
askingConfigValidated format how directory arguments absent validate = do
  let configured = how { variables = [variable | variable@(name, _) <- variables how, name /= "GIT_CONFIG"] }
      command = "config" : arguments
  result <- git configured directory command
  return $ case machineResponseAs format result of
    Right (ExitSuccess, raw) -> first (validationContext result) (validate raw)
    Right (ExitFailure 1, _) | silentReply result -> Right absent
    Right (ExitFailure 1, _) -> Left (queryContext format result "Git config exited with status 1 but returned output")
    _ -> Left (queryFailure format command result)

-- | The first line of an answer that is one line.
line :: ByteString -> ByteString
line = C.takeWhile (/= '\n')
