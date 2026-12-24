{-# LANGUAGE OverloadedStrings #-}

-- | The Git calls of Commit & Push.
module Publish.Git
  ( Git, openGit, openGitIn, forPlan, succeeded, complaint, readbackComplaint, git, gitAction, machineResponse
  , asking, askingAs, askingIfAnyAs, askingConfig, line, asBytes
  , observe, readAddresses
  ) where

import Control.Exception (IOException, evaluate, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (toLower)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Foreign (peekCStringLen, withCStringLen)
import GHC.IO.Encoding (TextEncoding, getFileSystemEncoding, getForeignEncoding)
import System.Directory (doesFileExist)
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Process (CreateProcess(..), proc)
import Capture
import OS (Presence(..), pathPresence, sameDirectory)
import Publish.Decide
import Publish.Model
import Publish.Parse
import Publish.Text (pathBytes)

-- | The same executable and environment throughout Commit & Push. The
-- diagnostic context belongs only to the repository whose plan was confirmed.
data Git = Git FilePath [(String, String)] [Address]

forPlan :: Git -> Plan -> Git
forPlan (Git program variables _) plan = Git program variables (planAddresses plan)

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

-- | Masked, bounded text for the operator. Keep both streams when both spoke.
complaint :: CommandResult -> Trouble
complaint = describeFailure False

machineComplaint :: MachineFormat -> CommandResult -> Trouble
machineComplaint format = complaint . machineFailureDiagnostics format

readbackComplaint :: MachineFormat -> CommandResult -> Trouble
readbackComplaint format = describeFailure True . machineFailureDiagnostics format

describeFailure :: Bool -> CommandResult -> Trouble
describeFailure _ (LaunchFailed reason) = pathBytes reason
describeFailure labelSingle (Exited code captured) =
  case filter (not . B.null . snd) [("stdout", shown (capturedOut captured)), ("stderr", shown (capturedErr captured))] of
    [] -> status <> suffix
    [(_, text)] | not labelSingle -> text <> suffix
    streams -> C.intercalate "\n" [label <> " | " <> text | (label, text) <- streams] <> suffix
  where
    status = case code of
      ExitSuccess -> "Git reported success"
      ExitFailure n -> "Git ended with status " <> C.pack (show n) <> " and said nothing"
    suffix = case inputStatus captured of
      FeedIncomplete -> "\nGit's input feed did not finish"
      FeedFailed why -> "\nGit's input feed failed: " <> pathBytes why
      _ -> ""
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
-- out, so that each command works on the repository it is started in; Git itself names them. The ones that carry
-- configuration stay.
openGit :: IO (Either Trouble Git)
openGit = getEnvironment >>= openGitIn "git"

openGitIn :: FilePath -> [(String, String)] -> IO (Either Trouble Git)
openGitIn program inherited = do
  result <- askingAs RefLines (Git program inherited []) "." ["rev-parse", "--local-env-vars"]
  case result of
    Left trouble -> return (Left trouble)
    Right text -> do
      -- Materialize the machine reply and its selected environment at this
      -- acquisition. Parallel candidates and later previews share the result.
      inventory <- evaluate text
      let variables = [variable | variable@(name, _) <- inherited, name `notElem` selecting inventory]
      _ <- evaluate (foldr forceVariable () variables)
      return (Right (Git program variables []))
  where
    forceVariable (name, value) rest = foldr seq (foldr seq rest value) name
    selecting names = filter (`notElem` carryConfiguration) (map C.unpack (C.lines names))
    carryConfiguration = ["GIT_CONFIG", "GIT_CONFIG_PARAMETERS", "GIT_CONFIG_COUNT"]

git :: Git -> FilePath -> [ByteString] -> IO CommandResult
git how directory arguments = runGit how directory arguments "" MachineStdout

-- | Mutations need independent exit, input settlement and diagnostics, without
-- retaining an unbounded copy of what a hook or remote wrote.
gitAction :: Git -> FilePath -> [ByteString] -> ByteString -> IO CommandResult
gitAction how directory arguments input = runGit how directory arguments input Diagnostics

runGit :: Git -> FilePath -> [ByteString] -> ByteString -> StdoutMode -> IO CommandResult
runGit (Git program variables addresses) directory arguments input mode = do
  words' <- mapM argument arguments
  case sequence words' of
    Nothing -> return (LaunchFailed "a name cannot be passed to Git exactly in this locale")
    Just strings -> captureMasked addresses (Feed input) mode
      (proc program strings) { cwd = Just directory, env = Just variables }

-- | The string that becomes exactly these bytes as an argument of a process; none when there is no such string.
-- Arguments are encoded with the foreign encoding, which leaves out what it cannot represent without a word: a branch
-- name would lose a byte and could become the name of another branch.
argument :: ByteString -> IO (Maybe String)
argument bytes = getForeignEncoding >>= exactly bytes

-- | The string that names this path to the file system.
fileName :: ByteString -> IO (Maybe FilePath)
fileName bytes = getFileSystemEncoding >>= exactly bytes

exactly :: ByteString -> TextEncoding -> IO (Maybe String)
exactly bytes encoding
  | C.all (< '\x80') bytes = return (Just (C.unpack bytes))
  | otherwise = do
      attempt <- try $ do
        string <- B.useAsCStringLen bytes (peekCStringLen encoding) >>= \s -> evaluate (length s) >> return s
        back <- withCStringLen encoding string B.packCStringLen
        return (string, back)
      return $ case attempt :: Either IOException (String, ByteString) of
        Right (string, back) | back == bytes -> Just string
        _                                    -> Nothing

-- | A string that was read from the terminal as the bytes that were typed.
asBytes :: String -> IO ByteString
asBytes string = getFileSystemEncoding >>= \encoding -> withCStringLen encoding string B.packCStringLen

-- ---------------------------------------------------------------------------
-- Observing a repository

-- | Reads a repository's state from Git. None of these calls writes to the repository, its index file included:
-- @status@ may not take optional locks, and the comparison with HEAD may not refresh the index.
observe :: Git -> FilePath -> IO Facts
observe how directory = do
  places <- ask ["rev-parse", "--show-toplevel"]
  place <- case places of
    Left trouble -> return (Left trouble)
    Right root   -> located (line root)
  case place of
    Right AtCandidate -> observeHere how directory
    _ -> return (nothingRead { factPlace = place })
  where
    ask = asking how directory
    located root = fileName root >>= \name -> case name of
      Nothing   -> return (Left "the repository's location cannot be handled exactly in this locale")
      Just path -> either (Left . C.pack) (\same -> Right (if same then AtCandidate else Elsewhere root)) <$> sameDirectory directory path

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
  status <- (>>= parseStatus) <$> askingAs PathReadback how directory
    [ "--no-optional-locks", "status", "--porcelain=v2", "-z", "--branch", "--ahead-behind", "--no-renames"
    , "--untracked-files=all", "--ignore-submodules=dirty" ]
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
  answer <- asking how directory ("rev-parse" : concat [["--git-path", marker] | (marker, _) <- markers])
  references <- mapM resolves pseudoReferences
  case answer of
    Left trouble -> return (Left trouble)
    Right text
      | length paths /= length markers -> return (Left "the location of the Git directory cannot be read exactly")
      | otherwise -> do
          found <- mapM present (zip markers paths)
          return (merge <$> sequence found <*> sequence references)
      where paths = C.lines text
  where
    pseudoReferences = [("MERGE_HEAD", Merge), ("CHERRY_PICK_HEAD", CherryPick), ("REVERT_HEAD", Revert)]
    markers = pseudoReferences ++
      [ ("rebase-merge", Rebase), ("rebase-apply", RebaseOrApplyPatches), ("sequencer", Sequence)
      , ("BISECT_LOG", Bisect) ]
    merge paths references = Set.toAscList (Set.fromList (concat (paths ++ references)))

    -- A branch may be called MERGE_HEAD, too: then Git resolves the name to that branch.
    resolves (marker, operation) = do
      result <- git how directory ["rev-parse", "--verify", "--quiet", "--symbolic-full-name", marker]
      return $ do
        (code, text) <- machineResponseAs RefLines result
        case code of
          ExitSuccess   -> Right [InProgress operation marker | line text == marker]
          ExitFailure 1 -> Right []
          _             -> Left (machineComplaint RefLines result)

    present ((marker, operation), path) = do
      there <- exists path
      case there of
        Right True | operation == RebaseOrApplyPatches -> do
          applying <- exists (path <> "/applying")
          rebasing <- exists (path <> "/rebasing")
          return . Right . (: []) . (`InProgress` marker) $ case (applying, rebasing) of
            (Right True, Right False) -> ApplyPatches
            (Right False, Right True) -> Rebase
            _                         -> RebaseOrApplyPatches
        _ -> return ((\is -> [InProgress operation marker | is]) <$> there)

    exists path = fileName path >>= \name -> case name of
      Nothing     -> return (Left "the location of the Git directory cannot be handled exactly in this locale")
      Just string -> do
        presence <- pathPresence (directory </> string)
        return $ case presence of
          Present        -> Right True
          Absent         -> Right False
          Unknown reason -> Left (C.pack reason)

readUpstream :: Git -> FilePath -> Ref -> CommitId -> IO (Either Trouble Upstream, Either Trouble Route)
readUpstream how directory branch commit = do
  answer <- askingAs RefLines how directory
    [ "for-each-ref"
    , "--format=%(refname)%00%(objectname)%00%(upstream)%00%(upstream:remotename)%00%(upstream:remoteref)%00%(push)%00%(push:remotename)"
    , branch ]
  case answer of
    Left trouble -> return (Left trouble, Left trouble)
    Right text -> case [fields | record <- C.lines text, fields@(name : _) <- [B.split 0 record], name == branch] of
      [[_, points, tracking, remote, target, push, pushRemote]]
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
            mirror <- askingConfig how directory ["--type=bool", "--get", "remote." <> remote <> ".mirror"]
            return (upstream, Route push pushRemote . (== "true") . line <$> mirror)
      _ -> both "git for-each-ref: unexpected answer for the branch"
  where both trouble = return (Left trouble, Left trouble)

-- | The addresses Git itself would use for the remote.
readAddresses :: Git -> FilePath -> ByteString -> IO (Either Trouble Addresses)
readAddresses how directory remote = do
  fetch <- asking how directory ["remote", "get-url", "--", remote]
  push <- asking how directory ["remote", "get-url", "--push", "--all", "--", remote]
  return $ do
    from <- C.lines <$> fetch
    to <- C.lines <$> push
    case (from, to) of
      (first : _, _ : _) -> Right (Addresses first to)
      _                  -> Left "git remote get-url: no address"

readChanges :: Git -> FilePath -> Status -> IO (Either Trouble ([Change], [LeftOut]))
readChanges how directory status = do
  answer <- (>>= parseChanges) <$> askingAs PathReadback how directory
    [ "-c", "diff.autoRefreshIndex=false", "diff", "--raw", "--numstat", "-z", "--no-abbrev", "--no-renames"
    , "--no-ext-diff", "--no-textconv", "--no-color", "--ignore-submodules=dirty", "HEAD", "--" ]
  case answer of
    Left trouble -> return (Left trouble)
    Right listing -> do
      unchanged <- sameContent (openQuestions status listing)
      ignored <- ignoredSubmodules how directory status
      return ((\same skip -> commitChanges same skip status listing) <$> unchanged <*> ignored)
  where
    sameContent [] = return (Right Set.empty)
    sameContent open = do
      result <- runGit how directory ["hash-object", "--stdin-paths"]
        (C.unlines (map (quotedPath . fst) open)) MachineStdout
      return $ do
        (code, text) <- machineResponseAs ObjectLines result
        let objects = C.lines text
        if code == ExitSuccess && length objects == length open
          then Right (Set.fromList [path | ((path, old), new) <- zip open objects, old == new])
          else Left (machineComplaint ObjectLines result)

-- | The changed submodules whose new commits @git commit -a@ passes over: those with @ignore = all@ in
-- @.gitmodules@, and all of them with @diff.ignoreSubmodules = all@. The same setting for a submodule in the
-- repository's own configuration does not have that effect.
ignoredSubmodules :: Git -> FilePath -> Status -> IO (Either Trouble (Set.Set Path))
ignoredSubmodules how directory status
  | null moved = return (Right Set.empty)
  | otherwise = do
      everywhere <- askingConfig how directory ["--get", "diff.ignoreSubmodules"]
      described <- doesFileExist (directory </> ".gitmodules")
      perModule <- if described
        then askingConfig how directory ["-z", "--file", ".gitmodules", "--get-regexp", "^submodule\\..*\\.(path|ignore)$"]
        else return (Right "")
      return $ do
        setting <- everywhere
        modules <- parseConfig <$> perModule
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
askingAs format how directory arguments = do
  result <- git how directory arguments
  return $ do
    (code, text) <- machineResponseAs format result
    if code == ExitSuccess then Right text else Left (machineComplaint format result)

-- | For questions that Git answers with status 1 and silence when there is nothing to say.
askingIfAnyAs :: MachineFormat -> Git -> FilePath -> [ByteString] -> IO (Either Trouble ByteString)
askingIfAnyAs format how directory arguments = do
  result <- git how directory arguments
  return $ do
    (code, text) <- machineResponseAs format result
    case code of
      ExitSuccess   -> Right text
      ExitFailure 1 -> Right ""
      _             -> Left (machineComplaint format result)

-- | What the configuration says, as the commit and the push will see it. @git config@ alone obeys @GIT_CONFIG@ and
-- would answer from the file it names, so that variable is kept from it.
askingConfig :: Git -> FilePath -> [ByteString] -> IO (Either Trouble ByteString)
askingConfig (Git program variables addresses) directory =
  askingIfAnyAs OpaqueFacts (Git program [variable | variable@(name, _) <- variables, name /= "GIT_CONFIG"] addresses) directory . ("config" :)

-- | The first line of an answer that is one line.
line :: ByteString -> ByteString
line = C.takeWhile (/= '\n')
