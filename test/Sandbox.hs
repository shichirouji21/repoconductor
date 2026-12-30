{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Disposable places for tests: an environment built from nothing, repositories with local bare remotes, a record of
-- the Git commands the product runs, and snapshots to compare a repository with itself.
--
-- The product commits and pushes. So nothing here runs Git or the product before it has checked that every path
-- involved lies inside the sandbox.
module Sandbox
  ( withSharedTools, Sandbox(..), withSandbox, sandboxed, OutsideSandbox(..), home, holds, scanRoot
  , productEnvironment, fixtureEnvironment, requireInside, requireSafeRepositories
  , fixtureGit, fixtureGitFails, fixtureGitInput
  , Repo(..), newRepo, newClone, bareRemote, cloneOf, write, writeHook, commitAll, advanceRemote
  , Snapshot, snapshot, snapshotWithGitDirectory, assertUnchanged, differences
  , Call(..), recordedCalls, forgetCalls, writingCalls
  , holdCommand, releaseCommand, releaseOne, waitHeld, limitHolds, stillHeld, endedByRelease, eventually
  , fixtureProcess, writeProgram, installGitWrapper, exitCode, awaitExit
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, IOException, SomeException, bracket, mask, mask_, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import qualified GHC.Foreign as Foreign
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Directory hiding (createFileLink, isSymbolicLink)
import System.Environment (lookupEnv, setEnv)
import System.Exit (ExitCode(..))
import System.FilePath (addTrailingPathSeparator, isAbsolute, takeDirectory, (</>))
import System.IO (hClose)
import System.Posix.Files
import System.Posix.Temp (mkdtemp)
import System.Process
import Test.Tasty.HUnit

data Sandbox = Sandbox
  { sandboxRoot :: FilePath      -- ^ a new directory, by its resolved path
  , realGit     :: FilePath
  }

newtype OutsideSandbox = OutsideSandbox String deriving Show
instance Exception OutsideSandbox

home, tools, records, holds, scanRoot :: Sandbox -> FilePath
home sandbox      = sandboxRoot sandbox </> "home"
tools sandbox     = sandboxRoot sandbox </> "bin"
records sandbox   = sandboxRoot sandbox </> "calls"
holds sandbox     = sandboxRoot sandbox </> "holds"
scanRoot sandbox = sandboxRoot sandbox </> "work"

withSandbox :: (Sandbox -> IO a) -> IO a
withSandbox action = outerOwner >>= \kept -> sandboxed kept action

-- | Whether somebody around this suite removes what it leaves, once nothing can use it any more. ci/verify.py says so.
-- A program that a case started may outlive it, also a case that passed, and a look for processes does not show every
-- one. So the suite then removes nothing by itself.
outerOwner :: IO Bool
outerOwner = isJust <$> lookupEnv "REPOCONDUCTOR_SUITE_KEEP"

-- | A sandbox that stays afterwards or goes.
sandboxed :: forall a. Bool -> (Sandbox -> IO a) -> IO a
sandboxed kept action = do
  temporary <- canonicalizePath =<< getTemporaryDirectory
  -- A program that a failed case leaves at work can still write in here. That must not replace the reason of the
  -- failure, so an error of the removal counts only after a success.
  mask $ \restore -> do
    root <- mkdtemp (temporary </> "repoconductor-suite-")
    result <- try (restore (furnish root >>= action))
    removed <- try (unless kept (removePathForcibly root))
    case result of
      Left problem -> throwIO (problem :: SomeException)
      Right value -> either (throwIO :: IOException -> IO a) (const (return value)) removed

-- | Makes an empty directory a sandbox.
furnish :: FilePath -> IO Sandbox
furnish root = do
    git <- maybe (assertFailure "git is not on PATH") canonicalizePath =<< findExecutable "git"
    let sandbox = Sandbox root git
    forM_ [home, tools, records, holds, scanRoot] $ \place -> createDirectory (place sandbox)
    createDirectory (root </> "tmp")
    writeFile (root </> "gitconfig") $ unlines
      [ "[user]", "\tname = Sandbox", "\temail = sandbox@example.invalid"
      , "[init]", "\tdefaultBranch = main", "\ttemplateDir =", "[advice]", "\tdetachedHead = false" ]
    writeFile (root </> "gitconfig-fixtures") $ unlines ["[include]", "\tpath = gitconfig", "[maintenance]", "\tauto = false"]
    shared <- sharedTools
    createSymbolicLink (shared </> "git") (tools sandbox </> "git")
    createSymbolicLink (shared </> "hold-manual") (tools sandbox </> "hold-manual")
    createSymbolicLink git (tools sandbox </> "real-git")
    return sandbox

-- | Prepares what the sandboxes share, once for the whole run: the scripts they link to, because macOS examines each
-- new executable file for about 200 ms when it first runs, one after the other; and the repository that 'newRepo'
-- copies, because most of a test's time would go into making the same one again.
withSharedTools :: IO a -> IO a
withSharedTools action = do
  temporary <- canonicalizePath =<< getTemporaryDirectory
  kept <- outerOwner
  bracket (mkdtemp (temporary </> "repoconductor-tools-")) (unless kept . removePathForcibly) $ \directory -> do
    forM_ [("git", standIn), ("hook", hookRunner), ("hold-manual", manualHold)] $ \(name, script) ->
      writeProgram (directory </> name) script
    setEnv toolsVariable directory
    createDirectory (directory </> "model")
    model <- furnish (directory </> "model")
    makeRepo model (scanRoot model </> "model") =<< bareRemote model "model"
    action

toolsVariable :: String
toolsVariable = "REPOCONDUCTOR_SUITE_TOOLS"

sharedTools :: IO FilePath
sharedTools = lookupEnv toolsVariable >>= maybe (assertFailure "the shared tools are missing") return

-- | First on the product's PATH under the name of Git: it records the call, waits if the test holds that command, and
-- then becomes the real Git. The name it was started by leads to the sandbox.
standIn :: [String]
standIn =
  [ "#!/bin/sh"
  , "root=${0%/bin/*}"
  , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
  , "if [ -t 0 ]; then echo \"$*\" >> \"$root/given-the-terminal\"; fi"
  , "for word in \"$@\"; do"
  , "  case $word in"
  , "    status|symbolic-ref|update-index|commit|push|fetch)"
  ] ++ holdLoop ++
  [ "      break;;"
  , "  esac"
  , "done"
  , "exec \"$root/bin/real-git\" \"$@\""
  ]

-- | A program for a Manual command that waits the same way, under the command name @manual@.
manualHold :: [String]
manualHold = ["#!/bin/sh", "root=${0%/bin/*}", "word=manual"] ++ holdLoop

-- | Waits while the test holds @$word@. A wait ends by itself after a minute, so that no process outlives a failed test
-- for long. How it ended is recorded under the number of the hold: giving up is not a release, and neither is the end
-- of an earlier hold.
--
-- One call takes a pass by renaming it. Removing it would not do: on macOS (APFS) two calls that remove one file at the
-- same time are both told that they did.
holdLoop :: [String]
holdLoop =
  [ "      if [ -e \"$root/holds/$word\" ]; then"
  , "        number=none; { read -r number < \"$root/holds/$word\"; } 2>/dev/null"
  , "        printf '%s' \"$PWD\" > \"$root/holds/held-$word.$number.$$\""
  , "        turns=0; limit=3000"
  , "        if [ -e \"$root/holds/limit\" ]; then read -r limit < \"$root/holds/limit\"; fi"
  , "        while [ -e \"$root/holds/$word\" ] && ! mv \"$root/holds/pass-$word\" \"$root/holds/passed-$word.$$\" 2>/dev/null; do"
  , "          turns=$((turns + 1))"
  , "          [ $turns -lt $limit ] || { : > \"$root/holds/expired-$word.$number.$$\"; exit 97; }"
  , "          sleep 0.02"
  , "        done"
  , "        : > \"$root/holds/released-$word.$number.$$\""
  , "      fi"
  ]

-- | Every hook is a link to this script; what it does lies next to the link.
hookRunner :: [String]
hookRunner = ["#!/bin/sh", ". \"$0.sh\""]

-- | Let a child write the program so the suite never has a writable copy
-- that a concurrent launch could inherit. Linux refuses to start a program
-- while anyone still has it open for writing.
writeProgram :: FilePath -> [String] -> IO ()
writeProgram path content = do
  (code, _, said) <- readCreateProcessWithExitCode
    (fixtureProcess "/bin/sh" ["-c", "cat > \"$1\" && chmod 755 \"$1\"", "sh", path]) { env = Just [("PATH", "/usr/bin:/bin")] }
    (unlines content)
  unless (code == ExitSuccess) $ assertFailure ("cannot write the program " ++ path ++ ": " ++ said)

-- | Give one fixture additional Git behavior without editing the shared recorder.
installGitWrapper :: Sandbox -> [String] -> IO ()
installGitWrapper sandbox body = do
  let program = tools sandbox </> "git"
  renameFile program (tools sandbox </> "git-recorder")
  writeProgram program (["#!/bin/sh", "root=${0%/bin/*}"] ++ body ++ ["exec \"$root/bin/git-recorder\" \"$@\""])

-- | The environment of the product. Nothing of the caller's environment is in it.
productEnvironment :: Sandbox -> [(String, String)]
productEnvironment sandbox =
  [ ("HOME", home sandbox)
  , ("TMPDIR", sandboxRoot sandbox </> "tmp")
  , ("XDG_CONFIG_HOME", home sandbox </> ".config")
  , ("PATH", tools sandbox ++ ":/usr/bin:/bin:/usr/sbin:/sbin")
  , ("GIT_CONFIG_NOSYSTEM", "1")
  , ("GIT_CONFIG_GLOBAL", sandboxRoot sandbox </> "gitconfig")
  , ("GIT_ALLOW_PROTOCOL", "file")
  , ("GIT_CEILING_DIRECTORIES", sandboxRoot sandbox)
  , ("LC_ALL", "C")
  , ("TERM", "xterm")
  ]

-- | The environment in which fixtures are built: the same, with fixed dates and without Git's maintenance. That would
-- go on in the background after a commit, push or fetch, with a lock that a snapshot could catch. It is switched off in
-- a file and not in a variable, because Git does not hand such variables to the remote's side of a push.
fixtureEnvironment :: Sandbox -> [(String, String)]
fixtureEnvironment sandbox = filter ((/= "GIT_CONFIG_GLOBAL") . fst) (productEnvironment sandbox) ++
  [ ("GIT_CONFIG_GLOBAL", sandboxRoot sandbox </> "gitconfig-fixtures")
  , ("GIT_AUTHOR_DATE", "2026-01-02T03:04:05Z"), ("GIT_COMMITTER_DATE", "2026-01-02T03:04:05Z")]

-- ---------------------------------------------------------------------------
-- Failing closed

-- | Stops unless the path, with all links resolved, lies inside the sandbox, and the sandbox is a directory below the
-- temporary location.
requireInside :: Sandbox -> String -> FilePath -> IO ()
requireInside sandbox what path = do
  root <- canonicalizePath (sandboxRoot sandbox)
  there <- doesDirectoryExist root
  temporary <- canonicalizePath =<< getTemporaryDirectory
  unless (there && root == sandboxRoot sandbox && addTrailingPathSeparator temporary `isPrefixOf` root) $
    throwIO (OutsideSandbox ("the sandbox itself is not a new temporary directory: " ++ root))
  resolved <- canonicalizePath path
  unless (resolved == root || addTrailingPathSeparator root `isPrefixOf` resolved) $
    throwIO (OutsideSandbox (what ++ " is outside the sandbox: " ++ resolved))

-- | Stops unless every repository below the directory is rooted inside the sandbox and pushes and fetches only there.
-- A question that Git did not answer completely stops, too. A repository without a working tree has to be a bare one in
-- the directory's own @.git@. No answer is safe in two cases only: a repository without
-- a remote, where Git says nothing and reports 1, and a fixture whose @.git@ is an empty directory. That it is empty
-- is looked up here, because Git's word alone would also excuse a repository it could not read.
requireSafeRepositories :: Sandbox -> [(String, String)] -> FilePath -> IO ()
requireSafeRepositories sandbox environment directory = do
  maybe (throwIO (OutsideSandbox "HOME is not set")) (requireInside sandbox "HOME") (lookup "HOME" environment)
  requireInside sandbox "the scan root" directory
  repositories <- repositoriesBelow directory
  forM_ repositories $ \repository -> do
    let unanswered what (code, out, said) = throwIO (OutsideSandbox
          (what ++ " is unknown for " ++ repository ++ ": " ++ show code ++ " " ++ show (C.take 300 (out <> said))))
    hollow <- isHollow (repository </> ".git")
    place <- rawGit sandbox repository ["rev-parse", "--show-toplevel"] ""
    case place of
      (ExitSuccess, out, _) | Just top <- B.stripSuffix "\n" out, "/" `B.isPrefixOf` top ->
        localPath top >>= requireInside sandbox "a repository"
      (ExitFailure 128, "", said)
        | hollow, "fatal: not a git repository" `B.isPrefixOf` said -> return ()
        | not hollow, "fatal: this operation must be run in a work tree" `B.isPrefixOf` said -> do
            -- A bare repository as its .git, positively: that directory itself, and inside.
            bare <- rawGit sandbox repository ["rev-parse", "--is-bare-repository", "--absolute-git-dir"] ""
            own <- canonicalizePath (repository </> ".git")
            case bare of
              (ExitSuccess, answer, "") | Just directoryOfGit <- B.stripSuffix "\n" =<< B.stripPrefix "true\n" answer -> do
                found <- localPath directoryOfGit >>= canonicalizePath
                unless (found == own) $ unanswered "the place of the bare repository" bare
                requireInside sandbox "a repository" found
              _ -> unanswered "the place of the bare repository" bare
      _ -> unanswered "the place of the repository" place
    listing <- rawGit sandbox repository
      ["config", "-z", "--get-regexp", "^(remote\\..*\\.(url|pushurl)|url\\..*\\.(insteadof|pushinsteadof))$"] ""
    addresses <- case listing of
      (ExitSuccess, out, _) | Just found <- mapM addressIn =<< completeRecords out -> return found
      (ExitFailure 1, "", "") -> return []
      _ -> unanswered "where it pushes and fetches" listing
    forM_ addresses $ \address -> localPath address >>= requireLocal sandbox
  where
    isHollow path = do
      linked <- (either (const True) id :: Either IOException Bool -> Bool) <$> try (pathIsSymbolicLink path)
      there <- doesDirectoryExist path
      if there && not linked then null <$> listDirectory path else return False
    completeRecords out = case B.split 0 out of
      entries@(_ : _ : _) | B.null (last entries) -> Just (init entries)
      _                                           -> Nothing
    addressIn entry = case C.break (== '\n') entry of
      (key, value) | B.length value < 2         -> Nothing
                   | "url." `B.isPrefixOf` key -> Just (B.intercalate "." (init (drop 1 (C.split '.' key))))
                   | otherwise                 -> Just (B.drop 1 value)

-- | A path that Git printed, as the file system calls take it.
localPath :: ByteString -> IO FilePath
localPath bytes = do
  encoding <- getFileSystemEncoding
  B.useAsCStringLen bytes (Foreign.peekCStringLen encoding)

requireLocal :: Sandbox -> String -> IO ()
requireLocal sandbox address = case address of
  'f' : 'i' : 'l' : 'e' : ':' : '/' : '/' : rest -> requireInside sandbox "a remote" (dropWhile (/= '/') rest)
  _ | isAbsolute address -> requireInside sandbox "a remote" address
    | otherwise          -> throwIO (OutsideSandbox ("a remote is not addressed by path: " ++ address))

repositoriesBelow :: FilePath -> IO [FilePath]
repositoriesBelow directory = do
  here <- doesPathExist (directory </> ".git")
  names <- listDirectory directory
  children <- filterM (fmap not . pathIsSymbolicLink) =<<
    filterM doesDirectoryExist [directory </> name | name <- names, name /= ".git"]
  ([directory | here] ++) . concat <$> mapM repositoriesBelow children

-- ---------------------------------------------------------------------------
-- Children

-- | Tests start children outside Capture's launch lock. Even a short-lived
-- fixture could inherit a pipe before another thread marks it close-on-exec
-- and delay EOF for that thread. The ordinary suite bounds the descriptor
-- numbers of these pipes so close_fds reaches them.
fixtureProcess :: FilePath -> [String] -> CreateProcess
fixtureProcess program arguments = (proc program arguments) { close_fds = True }

-- | How a child ended, if it has. The question does not wait, and it is masked: the time limit of a test must not come
-- between waiting for the child and noting that this was done. A cleanup would go on to signal a number that is free.
exitCode :: ProcessHandle -> IO (Maybe ExitCode)
exitCode = mask_ . getProcessExitCode

-- | Asks until the child has ended. In between it can be interrupted, and then the child has not been waited for.
awaitExit :: ProcessHandle -> IO ExitCode
awaitExit process = exitCode process >>= maybe (threadDelay 500 >> awaitExit process) return

-- ---------------------------------------------------------------------------
-- Git for fixtures

rawGit :: Sandbox -> FilePath -> [String] -> ByteString -> IO (ExitCode, ByteString, ByteString)
rawGit sandbox directory arguments input = do
  requireInside sandbox "the working directory of Git" directory
  let environment = fixtureEnvironment sandbox
  maybe (return ()) (requireInside sandbox "HOME") (lookup "HOME" environment)
  withCreateProcess (fixtureProcess (realGit sandbox) arguments)
    { cwd = Just directory, env = Just environment, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe } $
      \stdinPipe stdoutPipe stderrPipe process -> case (stdinPipe, stdoutPipe, stderrPipe) of
        (Just i, Just o, Just e) -> do
          _ <- try (B.hPut i input >> hClose i) :: IO (Either IOException ())
          out <- B.hGetContents o
          err <- B.hGetContents e
          code <- awaitExit process
          return (code, out, err)
        _ -> assertFailure "no pipes for Git"

-- | Runs Git in a fixture and returns its output without the last line break. A failure fails the test.
fixtureGit :: Sandbox -> FilePath -> [String] -> IO ByteString
fixtureGit sandbox directory arguments = fixtureGitInput sandbox directory arguments ""

fixtureGitInput :: Sandbox -> FilePath -> [String] -> ByteString -> IO ByteString
fixtureGitInput sandbox directory arguments input = do
  (code, out, err) <- rawGit sandbox directory arguments input
  unless (code == ExitSuccess) $
    assertFailure ("fixture: git " ++ unwords arguments ++ " failed in " ++ directory ++ ":\n" ++ C.unpack (out <> err))
  return (maybe out id (B.stripSuffix "\n" out))

-- | Runs a Git command that is meant to stop, such as a merge with a conflict.
fixtureGitFails :: Sandbox -> FilePath -> [String] -> IO ()
fixtureGitFails sandbox directory arguments = do
  (code, out, _) <- rawGit sandbox directory arguments ""
  when (code == ExitSuccess) $
    assertFailure ("fixture: git " ++ unwords arguments ++ " was meant to fail:\n" ++ C.unpack out)

-- | A working repository and the bare repository it publishes to.
data Repo = Repo
  { repoPath   :: FilePath
  , repoRemote :: FilePath
  }

bareRemote :: Sandbox -> String -> IO FilePath
bareRemote sandbox name = do
  let path = sandboxRoot sandbox </> "remotes" </> name ++ ".git"
  createDirectoryIfMissing True path
  _ <- fixtureGit sandbox path ["init", "-q", "--bare"]
  return path

-- | A repository @work/NAME@ with the tracked files @a@ and @b@, in sync with its own remote.
newRepo :: Sandbox -> String -> IO Repo
newRepo sandbox name = do
  model <- (</> "model") <$> sharedTools
  let remote = sandboxRoot sandbox </> "remotes" </> map (\char -> if char == '/' then '-' else char) name ++ ".git"
      path = scanRoot sandbox </> name
  requireInside sandbox "a new repository" path
  copyTree (model </> "remotes" </> "model.git") remote
  copyTree (model </> "work" </> "model") path
  _ <- fixtureGit sandbox path ["remote", "set-url", "origin", remote]
  -- The copies are new files to Git; this makes its record of them current, as after a commit.
  _ <- fixtureGit sandbox path ["update-index", "--refresh"]
  return (Repo path remote)

makeRepo :: Sandbox -> FilePath -> FilePath -> IO ()
makeRepo sandbox path remote = do
  let git = fixtureGit sandbox path
  createDirectoryIfMissing True path
  _ <- git ["init", "-q"]
  write path "a" "one\n"
  write path "b" "one\n"
  _ <- git ["add", "."]
  _ <- git ["commit", "-q", "-m", "first"]
  _ <- git ["remote", "add", "origin", remote]
  _ <- git ["push", "-q", "-u", "origin", "main"]
  return ()

copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
  createDirectoryIfMissing True to
  names <- listDirectory from
  forM_ names $ \name -> do
    directory <- doesDirectoryExist (from </> name)
    (if directory then copyTree else copyFileWithMetadata) (from </> name) (to </> name)

-- | Another clone of a repository's remote, outside the scan root.
newClone :: Sandbox -> Repo -> String -> IO FilePath
newClone sandbox repo name = cloneOf sandbox (repoRemote repo) (sandboxRoot sandbox </> "elsewhere" </> name)

cloneOf :: Sandbox -> FilePath -> FilePath -> IO FilePath
cloneOf sandbox remote path = do
  createDirectoryIfMissing True (takeDirectory path)
  requireInside sandbox "a clone" (takeDirectory path)
  _ <- fixtureGit sandbox (takeDirectory path) ["clone", "-q", remote, path]
  return path

-- | Someone else publishes a commit that changes the file @a@.
advanceRemote :: Sandbox -> Repo -> ByteString -> IO ()
advanceRemote sandbox repo content = do
  n <- length <$> (listDirectory (sandboxRoot sandbox </> "elsewhere") `orElse` return [])
  other <- newClone sandbox repo ("other-" ++ show n)
  write other "a" content
  commitAll sandbox other "theirs"
  _ <- fixtureGit sandbox other ["push", "-q"]
  return ()

orElse :: IO a -> IO a -> IO a
orElse action other = do
  result <- try action
  either (\problem -> const other (problem :: IOException)) return result

write :: FilePath -> FilePath -> ByteString -> IO ()
write directory name content = do
  createDirectoryIfMissing True (takeDirectory (directory </> name))
  B.writeFile (directory </> name) content

-- | A hook that proves it ran by writing its name to @hook-ran@ in the Git directory, and then runs the given lines.
writeHook :: FilePath -> String -> [String] -> IO ()
writeHook gitDirectory name body = do
  let path = gitDirectory </> "hooks" </> name
  createDirectoryIfMissing True (takeDirectory path)
  writeFile (path ++ ".sh") (unlines (("echo " ++ name ++ " >> '" ++ (gitDirectory </> "hook-ran") ++ "'") : body))
  shared <- sharedTools
  removePathForcibly path
  createSymbolicLink (shared </> "hook") path

commitAll :: Sandbox -> FilePath -> String -> IO ()
commitAll sandbox directory message = do
  _ <- fixtureGit sandbox directory ["add", "-A"]
  _ <- fixtureGit sandbox directory ["commit", "-q", "-m", message]
  return ()

-- ---------------------------------------------------------------------------
-- Snapshots

-- | Named parts of a repository's state with their exact content.
newtype Snapshot = Snapshot (Map String ByteString) deriving Eq

-- | Index entries, HEAD, every reference, the repository's configuration, the markers of unfinished operations, every
-- file of the working tree with its mode and content, and HEAD and the references of the remotes in the sandbox.
--
-- Two snapshots are equal only if both were made: a question that Git does not answer and a configured remote that is
-- not there fail the test.
snapshot :: Sandbox -> FilePath -> IO Snapshot
snapshot sandbox directory = do
  gitDirectory <- gitDirectoryOf directory
  -- With the reftable format HEAD and the operation markers are not files, so Git is asked for them.
  inTables <- doesDirectoryExist (gitDirectory </> "reftable")
  let ask absence (name, arguments) = do
        (code, out, err) <- rawGit sandbox directory arguments ""
        case code of
          ExitSuccess -> return (name, "found\n" <> out)
          ExitFailure 1 | absence, B.null out, B.null err -> return (name, "none")
          _ -> assertFailure ("no snapshot of " ++ directory ++ ": git " ++ unwords arguments ++ ": " ++ show code
            ++ "\n" ++ C.unpack (out <> err))
  index <- ask False ("index", ["ls-files", "--stage", "-z"])
  references <- ask False ("references", ["for-each-ref", "--format=%(refname) %(objectname)"])
  configuration <- ask False ("configuration", ["config", "--local", "--list", "-z"])
  pseudo <- if not inTables then return [] else mapM (ask True) $
    ("HEAD's target", ["symbolic-ref", "--quiet", "HEAD"])
      : [(name ++ " resolved", ["rev-parse", "--verify", "--quiet", name]) | name <- ["HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD"]]
  markers <- concat <$> mapM (\name -> filesBelow ("marker " ++ name) (gitDirectory </> name))
    ["HEAD", "MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD", "rebase-merge", "rebase-apply", "sequencer", "BISECT_LOG"]
  files <- filesOfTree directory
  published <- fmap concat $ forM (remoteAddresses (snd configuration)) $ \address -> do
    path <- localPath address
    requireInside sandbox "a remote" path
    there <- doesFileExist (path </> "HEAD")
    unless there $ assertFailure ("no snapshot of " ++ directory ++ ": there is no remote at " ++ path)
    state <- concat <$> mapM (\name -> filesBelow ("remote " ++ path ++ " " ++ name) (path </> name)) ["HEAD", "refs", "packed-refs"]
    forM_ state $ \(name, content) -> when ("unreadable" `B.isSuffixOf` content) $
      assertFailure ("no snapshot of " ++ directory ++ ": cannot read " ++ name)
    return state
  return (Snapshot (Map.fromList (index : references : configuration : pseudo ++ markers ++ files ++ published)))
  where
    remoteAddresses listing =
      [ maybe address (C.dropWhile (/= '/')) (B.stripPrefix "file://" address)
      | entry <- B.split 0 (B.drop (B.length "found\n") listing)
      , let (key, value) = C.break (== '\n') entry
      , any (`B.isSuffixOf` key) [".url", ".pushurl"], "remote." `B.isPrefixOf` key
      , let address = B.drop 1 value ]

-- | Where the repository of a working tree keeps its own state; a linked worktree names the place in a file.
gitDirectoryOf :: FilePath -> IO FilePath
gitDirectoryOf directory = do
  linked <- doesFileExist (directory </> ".git")
  if not linked then return (directory </> ".git") else do
    content <- B.readFile (directory </> ".git")
    maybe (assertFailure ("unexpected " ++ directory ++ "/.git")) (return . (directory </>) . C.unpack . C.takeWhile (/= '\n'))
      (B.stripPrefix "gitdir: " content)

-- | The same and in addition every file in the Git directory: the index file and the object store included. For a
-- linked worktree that is its own part and the part it shares.
snapshotWithGitDirectory :: Sandbox -> FilePath -> IO Snapshot
snapshotWithGitDirectory sandbox directory = do
  Snapshot parts <- snapshot sandbox directory
  gitDirectory <- gitDirectoryOf directory
  shared <- doesFileExist (gitDirectory </> "commondir")
  files <- filesBelow "git" gitDirectory
  common <- if shared then filesBelow "shared git" (takeDirectory (takeDirectory gitDirectory)) else return []
  return (Snapshot (Map.union parts (Map.fromList (files ++ common))))

filesOfTree :: FilePath -> IO [(String, ByteString)]
filesOfTree directory = do
  names <- filter (/= ".git") <$> listDirectory directory
  concat <$> mapM (\name -> filesBelow ("file " ++ name) (directory </> name)) names

-- | Every file and link at or below a path, with its mode and content. What cannot be read is named as such.
filesBelow :: String -> FilePath -> IO [(String, ByteString)]
filesBelow label path = do
  found <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case found of
    Left _ -> return []
    Right status
      | isSymbolicLink status -> do
          target <- readSymbolicLink path
          return [(label, C.pack ("link to " ++ target))]
      | isDirectory status -> do
          listed <- try (listDirectory path) :: IO (Either IOException [FilePath])
          case listed of
            Left _      -> return [(label ++ "/", mode status <> " unreadable")]
            Right names -> ((label ++ "/", mode status) :) . concat <$>
              mapM (\name -> filesBelow (label ++ "/" ++ name) (path </> name)) (sort names)
      | isRegularFile status -> do
          content <- try (B.readFile path) :: IO (Either IOException ByteString)
          return [(label, mode status <> "\n" <> either (const "unreadable") id content)]
      | otherwise -> return [(label, "special file")]
  where mode = C.pack . show . fileMode

differences :: Snapshot -> Snapshot -> [String]
differences (Snapshot before) (Snapshot after) =
  [ name ++ ": " ++ short (Map.lookup name before) ++ " -> " ++ short (Map.lookup name after)
  | name <- Map.keys (Map.union before after), Map.lookup name before /= Map.lookup name after ]
  where short = maybe "(nothing)" (show . C.take 300)

assertUnchanged :: String -> Snapshot -> Snapshot -> Assertion
assertUnchanged what before after = case differences before after of
  []      -> return ()
  changed -> assertFailure (what ++ " changed:\n" ++ unlines changed)

-- ---------------------------------------------------------------------------
-- The record of Git calls

data Call = Call
  { callDirectory :: FilePath
  , callArguments :: [ByteString]
  } deriving (Eq, Show)

recordedCalls :: Sandbox -> IO [Call]
recordedCalls sandbox = do
  names <- listDirectory (records sandbox)
  forM names $ \name -> do
    content <- B.readFile (records sandbox </> name)
    case B.split 0 content of
      directory : arguments@(_ : _) -> return (Call (C.unpack directory) (init arguments))
      _                             -> assertFailure ("a recorded call is incomplete: " ++ show content)

forgetCalls :: Sandbox -> IO ()
forgetCalls sandbox = listDirectory (records sandbox) >>= mapM_ (removeFile . (records sandbox </>))

-- | The calls that are not known to be pure queries. The list names forms of commands, options included, that were
-- measured to write nothing; whatever is not on it counts as writing.
writingCalls :: [Call] -> [Call]
writingCalls = filter (not . query . callArguments)
  where
    query arguments = case arguments of
      "--no-optional-locks" : "status" : _                           -> True
      "-c" : "diff.autoRefreshIndex=false" : "diff" : _              -> True
      "rev-parse" : _                                                -> True
      ["symbolic-ref", "--quiet", "HEAD"]                            -> True
      "for-each-ref" : _                                             -> True
      "hash-object" : options                                        -> "-w" `notElem` options
      "rev-list" : _                                                 -> True
      "diff-tree" : _                                                -> True
      "remote" : "get-url" : _                                       -> True
      "config" : options                                             -> any (`elem` options) ["--get", "--get-regexp", "--list"] || options == ["--system", "--edit"]
      ["var", _]                                                     -> True
      _                                                              -> False

-- ---------------------------------------------------------------------------
-- Holding a step

-- | From now on the product's calls of this Git command wait until it is released. Each hold of a command has a number
-- of its own.
holdCommand, releaseCommand :: Sandbox -> String -> IO ()
holdCommand sandbox command = do
  number <- maybe 1 (+ 1) <$> holdNumber sandbox command
  writeFile (holds sandbox </> "number-" ++ command) (show number)
  -- With its content from the first moment, for a call that comes right now.
  writeFile (holds sandbox </> "next-" ++ command) (show number ++ "\n")
  renameFile (holds sandbox </> "next-" ++ command) (holds sandbox </> command)
releaseCommand sandbox command = removePathForcibly (holds sandbox </> command)

holdNumber :: Sandbox -> String -> IO (Maybe Int)
holdNumber sandbox command = do
  let record = holds sandbox </> "number-" ++ command
  there <- doesFileExist record
  if there then Just . read . C.unpack <$> B.readFile record else return Nothing

-- | Lets one waiting call go on; later ones wait again.
releaseOne :: Sandbox -> String -> IO ()
releaseOne sandbox command = writeFile (holds sandbox </> "pass-" ++ command) ""

-- | Waits until the given number of calls of a held command have come to wait, and returns the directories they were made in.
waitHeld :: Sandbox -> String -> Int -> IO [FilePath]
waitHeld sandbox command count = eventually ("git " ++ command ++ " held " ++ show count ++ " times") $ do
  names <- filter (("held-" ++ command ++ ".") `isPrefixOf`) <$> listDirectory (holds sandbox)
  directories <- mapM (fmap C.unpack . B.readFile . (holds sandbox </>)) names
  return (if length (filter (not . null) directories) >= count then Just (sort directories) else Nothing)

-- | The number of turns, of about 20 ms and more, after which a held call gives up in this sandbox.
limitHolds :: Sandbox -> Int -> IO ()
limitHolds sandbox turns = writeFile (holds sandbox </> "limit") (show turns ++ "\n")

-- | The calls that came to wait in the latest hold of this command, and those of them that went on by their release or
-- gave up.
holdMarks :: Sandbox -> String -> IO ([String], [String], [String])
holdMarks sandbox command = do
  number <- holdNumber sandbox command >>= maybe (assertFailure (command ++ " was never held")) return
  names <- listDirectory (holds sandbox)
  let marked kind = sort
        [ drop (length prefix) name
        | let prefix = kind ++ "-" ++ command ++ "." ++ show number ++ ".", name <- names, prefix `isPrefixOf` name ]
  return (marked "held", marked "released", marked "expired")

-- | Every call that came to wait in the latest hold still waits. Looked at after a key was sent, this says that the key
-- was sent during the hold.
stillHeld :: Sandbox -> String -> Assertion
stillHeld sandbox command = do
  marks@(held, released, expired) <- holdMarks sandbox command
  unless (not (null held) && null released && null expired) $
    assertFailure (command ++ " is not held any more (held, released, gave up): " ++ show marks)

-- | Waits until every call of the latest hold has gone on, and fails if one of them gave up instead.
endedByRelease :: Sandbox -> String -> Assertion
endedByRelease sandbox command = eventually ("the end of the held " ++ command) $ do
  marks@(held, released, expired) <- holdMarks sandbox command
  unless (null expired) $
    assertFailure ("a held " ++ command ++ " gave up (held, released, gave up): " ++ show marks)
  return (if not (null held) && released == held then Just () else Nothing)

-- | Polls for a state of the file system, up to twenty seconds. Not for waiting on a terminal: see "Terminal".
eventually :: String -> IO (Maybe a) -> IO a
eventually what look = go (4000 :: Int)
  where
    go 0 = assertFailure ("did not happen in time: " ++ what)
    go n = look >>= maybe (threadDelay 5000 >> go (n - 1)) return
