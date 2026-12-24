{-# LANGUAGE OverloadedStrings #-}

-- | Disposable places for tests: an environment built from nothing, repositories with local bare remotes, a record of
-- the Git commands the product runs, and snapshots to compare a repository with itself.
--
-- The product commits and pushes. So nothing here runs Git or the product before it has checked that every path
-- involved lies inside the sandbox.
module Sandbox
  ( withSharedTools, Sandbox(..), withSandbox, OutsideSandbox(..), home, holds, scanRoot
  , productEnvironment, fixtureEnvironment, requireInside, requireSafeRepositories
  , fixtureGit, fixtureGitFails, fixtureGitInput
  , Repo(..), newRepo, newClone, bareRemote, cloneOf, write, writeHook, commitAll, advanceRemote
  , Snapshot, snapshot, snapshotWithGitDirectory, assertUnchanged, differences
  , Call(..), recordedCalls, forgetCalls, writingCalls
  , holdCommand, releaseCommand, releaseOne, waitHeld, eventually, installGitWrapper
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, IOException, bracket, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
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
withSandbox action = do
  temporary <- canonicalizePath =<< getTemporaryDirectory
  bracket (mkdtemp (temporary </> "repoconductor-suite-")) removePathForcibly $ \root ->
    furnish root >>= action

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
    shared <- sharedTools
    createSymbolicLink (shared </> "git") (tools sandbox </> "git")
    createSymbolicLink git (tools sandbox </> "real-git")
    return sandbox

-- | Prepares what the sandboxes share, once for the whole run: the scripts they link to, because macOS examines each
-- new executable file for about 200 ms when it first runs, one after the other; and the repository that 'newRepo'
-- copies, because most of a test's time would go into making the same one again.
withSharedTools :: IO a -> IO a
withSharedTools action = do
  temporary <- canonicalizePath =<< getTemporaryDirectory
  bracket (mkdtemp (temporary </> "repoconductor-tools-")) removePathForcibly $ \directory -> do
    forM_ [("git", standIn), ("hook", hookRunner)] $ \(name, script) -> do
      writeFile (directory </> name) (unlines script)
      setFileMode (directory </> name) 0o755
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
-- then becomes the real Git. The name it was started by leads to the sandbox. A wait ends by itself after a minute,
-- so that no process outlives a failed test for long.
standIn :: [String]
standIn =
  [ "#!/bin/sh"
  , "root=${0%/bin/*}"
  , "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\""
  , "if [ -t 0 ]; then echo \"$*\" >> \"$root/given-the-terminal\"; fi"
  , "for word in \"$@\"; do"
  , "  case $word in"
  , "    status|symbolic-ref|update-index|commit|push|fetch)"
  , "      if [ -e \"$root/holds/$word\" ]; then"
  , "        printf '%s' \"$PWD\" > \"$root/holds/held-$word.$$\""
  , "        turns=0"
  , "        while [ -e \"$root/holds/$word\" ] && ! rm \"$root/holds/pass-$word\" 2>/dev/null; do"
  , "          turns=$((turns + 1)); [ $turns -lt 3000 ] || exit 97"
  , "          sleep 0.02"
  , "        done"
  , "      fi"
  , "      break;;"
  , "  esac"
  , "done"
  , "exec \"$root/bin/real-git\" \"$@\""
  ]

-- | Every hook is a link to this script; what it does lies next to the link.
hookRunner :: [String]
hookRunner = ["#!/bin/sh", ". \"$0.sh\""]

-- | Give one fixture additional Git behavior without editing the shared recorder.
installGitWrapper :: Sandbox -> [String] -> IO ()
installGitWrapper sandbox body = do
  let program = tools sandbox </> "git"
  renameFile program (tools sandbox </> "git-recorder")
  writeFile program (unlines (["#!/bin/sh", "root=${0%/bin/*}"] ++ body
    ++ ["exec \"$root/bin/git-recorder\" \"$@\""]))
  setFileMode program 0o755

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

-- | The environment in which fixtures are built: the same, with fixed dates.
fixtureEnvironment :: Sandbox -> [(String, String)]
fixtureEnvironment sandbox = productEnvironment sandbox ++
  [("GIT_AUTHOR_DATE", "2026-01-02T03:04:05Z"), ("GIT_COMMITTER_DATE", "2026-01-02T03:04:05Z")]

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
requireSafeRepositories :: Sandbox -> [(String, String)] -> FilePath -> IO ()
requireSafeRepositories sandbox environment directory = do
  maybe (throwIO (OutsideSandbox "HOME is not set")) (requireInside sandbox "HOME") (lookup "HOME" environment)
  requireInside sandbox "the scan root" directory
  repositories <- repositoriesBelow directory
  forM_ repositories $ \repository -> do
    (code, top, _) <- rawGit sandbox repository ["rev-parse", "--show-toplevel"] ""
    when (code == ExitSuccess) $ requireInside sandbox "a repository" (C.unpack (C.takeWhile (/= '\n') top))
    (_, addresses, _) <- rawGit sandbox repository
      ["config", "-z", "--get-regexp", "^(remote\\..*\\.(url|pushurl)|url\\..*\\.(insteadof|pushinsteadof))$"] ""
    forM_ (B.split 0 addresses) $ \entry -> unless (B.null entry) $ do
      let (key, value) = C.break (== '\n') entry
          address | "url." `B.isPrefixOf` key = B.intercalate "." (init (drop 1 (C.split '.' key)))
                  | otherwise                 = B.drop 1 value
      requireLocal sandbox (C.unpack address)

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
-- Git for fixtures

rawGit :: Sandbox -> FilePath -> [String] -> ByteString -> IO (ExitCode, ByteString, ByteString)
rawGit sandbox directory arguments input = do
  requireInside sandbox "the working directory of Git" directory
  let environment = fixtureEnvironment sandbox
  maybe (return ()) (requireInside sandbox "HOME") (lookup "HOME" environment)
  withCreateProcess (proc (realGit sandbox) arguments)
    { cwd = Just directory, env = Just environment, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe } $
      \stdinPipe stdoutPipe stderrPipe process -> case (stdinPipe, stdoutPipe, stderrPipe) of
        (Just i, Just o, Just e) -> do
          _ <- try (B.hPut i input >> hClose i) :: IO (Either IOException ())
          out <- B.hGetContents o
          err <- B.hGetContents e
          code <- waitForProcess process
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
snapshot :: Sandbox -> FilePath -> IO Snapshot
snapshot sandbox directory = do
  gitDirectory <- gitDirectoryOf directory
  -- With the reftable format HEAD and the operation markers are not files, so Git is asked for them.
  inTables <- doesDirectoryExist (gitDirectory </> "reftable")
  let ask (name, arguments) = do
        (code, out, err) <- rawGit sandbox directory arguments ""
        return (name, C.pack (show code) <> "\n" <> out <> (if code == ExitSuccess then "" else err))
  index <- ask ("index", ["ls-files", "--stage", "-z"])
  references <- ask ("references", ["for-each-ref", "--format=%(refname) %(objectname)"])
  configuration <- ask ("configuration", ["config", "--local", "--list", "-z"])
  pseudo <- if not inTables then return [] else mapM ask $
    ("HEAD's target", ["symbolic-ref", "--quiet", "HEAD"])
      : [(name ++ " resolved", ["rev-parse", "--verify", "--quiet", name]) | name <- ["HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD"]]
  markers <- concat <$> mapM (\name -> filesBelow ("marker " ++ name) (gitDirectory </> name))
    ["HEAD", "MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD", "rebase-merge", "rebase-apply", "sequencer", "BISECT_LOG"]
  files <- filesOfTree directory
  published <- fmap concat $ forM (remotePaths (snd configuration)) $ \path -> do
    exists <- doesDirectoryExist path
    if exists
      then concat <$> mapM (\name -> filesBelow ("remote " ++ path ++ " " ++ name) (path </> name)) ["HEAD", "refs", "packed-refs"]
      else return [("remote " ++ path, "missing")]
  return (Snapshot (Map.fromList (index : references : configuration : pseudo ++ markers ++ files ++ published)))
  where
    remotePaths listing =
      [ if "file://" `isPrefixOf` address then dropWhile (/= '/') (drop 7 address) else address
      | entry <- B.split 0 listing
      , let (key, value) = C.break (== '\n') (maybe entry id (B.stripPrefix "ExitSuccess\n" entry))
      , any (`B.isSuffixOf` key) [".url", ".pushurl"], "remote." `B.isPrefixOf` key
      , let address = C.unpack (B.drop 1 value) ]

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
      "config" : options                                             -> any (`elem` options) ["--get", "--get-regexp"]
      _                                                              -> False

-- ---------------------------------------------------------------------------
-- Holding a step

-- | From now on the product's calls of this Git command wait until it is released.
holdCommand, releaseCommand :: Sandbox -> String -> IO ()
holdCommand sandbox command = writeFile (holds sandbox </> command) ""
releaseCommand sandbox command = removePathForcibly (holds sandbox </> command)

-- | Lets one waiting call go on; later ones wait again.
releaseOne :: Sandbox -> String -> IO ()
releaseOne sandbox command = writeFile (holds sandbox </> "pass-" ++ command) ""

-- | Waits until the given number of calls of a held command have come to wait, and returns the directories they were made in.
waitHeld :: Sandbox -> String -> Int -> IO [FilePath]
waitHeld sandbox command count = eventually ("git " ++ command ++ " held " ++ show count ++ " times") $ do
  names <- filter (("held-" ++ command ++ ".") `isPrefixOf`) <$> listDirectory (holds sandbox)
  directories <- mapM (fmap C.unpack . B.readFile . (holds sandbox </>)) names
  return (if length (filter (not . null) directories) >= count then Just (sort directories) else Nothing)

-- | Polls for a state of the file system, up to twenty seconds. Not for waiting on a terminal: see "Terminal".
eventually :: String -> IO (Maybe a) -> IO a
eventually what look = go (4000 :: Int)
  where
    go 0 = assertFailure ("did not happen in time: " ++ what)
    go n = look >>= maybe (threadDelay 5000 >> go (n - 1)) return
