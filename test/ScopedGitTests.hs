{-# LANGUAGE OverloadedStrings #-}

-- | Exercise the product's own reads and launches. Git itself may still
-- inspect a submodule or read an include while working in an allowed tree.
module ScopedGitTests (scopedGitTests) where

import Control.Monad (forM, forM_, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import System.Directory (canonicalizePath, createDirectory, doesFileExist, listDirectory, removeFile, renameDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Fixtures (withSubmodule)
import Sandbox
import Terminal
import TerminalTests (act, ask, linesOfDetails, menu, promptBy, question, rowOf, settled, withProductWindow)

data Target = Populated | Inactive | Incoming | Admin | Common | Include | Receiver
  deriving (Bounded, Enum, Eq, Show)

data When = Initially | During | Allowed | Renewed | BeforePush deriving (Eq, Show)

scopedGitTests :: TestTree
scopedGitTests = testGroup "scoped Git"
  [ testCase (show target ++ " " ++ show phase) (withSandbox (exercise target phase))
  | target <- [minBound .. maxBound]
  , phase <- [Initially, During, Allowed] ++ [p | target == Receiver, p <- [Renewed, BeforePush]] ]

-- All cases have one row. The original owner, the settings and the
-- addresses remain unchanged even when the exclusion starts matching.
prepare :: Sandbox -> Repo -> Target -> IO FilePath
prepare box repo target = case target of
  Populated -> withSubmodule box path >> return (path </> "sub")
  Inactive -> do
    withSubmodule box path
    git ["submodule", "deinit", "-f", "--", "sub"]
    -- Git would never fetch it, but the overlap check still needs the store.
    git ["config", "fetch.recurseSubmodules", "false"]
    return (path </> ".git/modules/sub")
  Incoming -> do
    withSubmodule box path
    git ["branch", "side"]
    git ["config", "submodule.recurse", "true"]
    let nested = path </> "vendor/SCOPED-SECRET"
    git ["init", "-q", nested]
    return nested
  Admin -> do
    renameDirectory (path </> ".git") hidden
    writeFile (path </> ".git") ("gitdir: " ++ hidden ++ "\n")
    return hidden
  Common -> do
    -- Keep the linked worktree's own admin directory outside its common
    -- store, so checking the gitfile alone cannot catch the exclusion.
    let admin = root </> "private-admin"
        common = hidden </> ".git"
    renameDirectory path hidden
    void (fixtureGit box hidden ["worktree", "add", "-q", "-b", "side", path])
    renameDirectory (common </> "worktrees/source") admin
    writeFile (admin </> "commondir") (common ++ "\n")
    writeFile (path </> ".git") ("gitdir: " ++ admin ++ "\n")
    return common
  Include -> do
    other <- newClone box repo "SCOPED-SECRET"
    write other "included" "[example]\n\tvalue = INCLUDE-CANARY\n"
    git ["config", "include.path", other </> "included"]
    return other
  Receiver -> do
    createSymbolicLink (repoRemote repo) hidden
    git ["remote", "set-url", "origin", hidden]
    write path "a" "unpublished change\n"
    return (repoRemote repo)
  where
    path = repoPath repo
    root = sandboxRoot box
    hidden = root </> "SCOPED-SECRET"
    git = void . fixtureGit box path

-- The shim records the physical cwd and explicit Git store as well as
-- argv. A prohibited write is recorded and refused even in a broken build.
-- Only the rule link changes, after Git has answered a specific question
-- and before its caller can continue. There is only one worker.
instrument :: Sandbox -> FilePath -> Target -> When -> IO ()
instrument box denied target phase = do
  let root = sandboxRoot box
      unused = root </> "unused"
  createDirectory unused
  createDirectory (root </> "probes")
  createSymbolicLink denied (root </> "denied")
  createSymbolicLink (if phase == Initially then denied else unused) (home box </> "scope")
  write (home box) ".config/repoconductor/config.toml" "[discovery]\nignored_paths = ['~/scope']\n"
  when (phase == Initially) (write root "changed" "")
  installGitWrapper box $
    [ "here=$(pwd -P) || exit 91"
    , "phase=before; if [ -f \"$root/changed\" ]; then phase=blocked; fi"
    , "printf '%s\\0' \"$phase\" \"$here\" \"${GIT_DIR-}\" \"$@\" > \"$root/probes/$$\" || exit 92" ]
    ++ [ "case $1 in " ++ forbidden ++ ") : > \"$root/attempt\"; exit 93;; esac" | phase /= Allowed ]
    ++ (if phase == BeforePush then
          [ "if [ \"$1\" = commit ]; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit $?; : > \"$root/committed\"; exit 0; fi" ]
        else [])
    ++ (if phase `elem` [During, BeforePush] then
          [ "if [ \"$phase\" = before ] && " ++ trigger ++ "; then"
          , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
          , "  rm \"$HOME/scope\" && ln -s \"$root/denied\" \"$HOME/scope\" && : > \"$root/changed\" || exit 94"
          , "  exit 0; fi" ]
        else [])
  where
    forbidden = "fetch|pull|switch|push|update-index" ++ if phase == BeforePush then "" else "|commit"
    second = " && { [ -f \"$root/once\" ] || { : > \"$root/once\"; false; }; }"
    trigger = case target of
      Populated -> "[ \"$here\" = \"$root/work/source/sub\" ] && [ \"$1 $2\" = 'rev-parse --absolute-git-dir' ]"
      Inactive -> storeQuery
      Incoming -> storeQuery  -- The incoming tree has already been inspected, and must be visited again.
      Include -> "[ \"$1 $2\" = 'config --list' ]" ++ second
      Receiver | phase == BeforePush -> "[ -f \"$root/committed\" ] && [ \"$1 $2 $3\" = 'remote get-url --push' ]" ++ second
               | otherwise -> "[ -f \"$root/confirmed\" ] && [ \"$3\" = diff ]"
      _ -> "[ \"$1 $2\" = 'rev-parse --absolute-git-dir' ]"
    storeQuery = "[ \"${GIT_DIR-}\" = \"$root/work/source/.git/modules/sub\" ] && [ \"$1 $2\" = 'config --list' ]"

exercise :: Target -> When -> Sandbox -> Assertion
exercise target phase box = do
  repo <- newRepo box "source"
  let path = repoPath repo
      root = sandboxRoot box
      git = fixtureGit box path
      remote = fixtureGit box (repoRemote repo) ["rev-parse", "main"]
      verb = case target of
        Receiver -> "Commit & Push"
        Incoming -> "Switch"
        _ -> "Fetch"
  denied <- prepare box repo target
  admin <- C.unpack <$> git ["rev-parse", "--absolute-git-dir"]
  let index = B.readFile (admin </> "index")
  original <- snapshot box path
  bytes <- index
  previous <- remote
  instrument box denied target phase
  forgetCalls box
  withProductWindow 48 160 box ["--no-startup-refresh", "--jobs", "1", "--debug"] $ \t -> do
    menu t
    case target of
      Receiver -> publication box t phase
      Incoming -> promptBy t [("a", "(S)witch"), ("s", "Branch:")] >> send t "side\r" >> menu t
      _ -> act t "f"
    doesFileExist (root </> "attempt") >>= (@?= False)
    doesFileExist (root </> "changed") >>= (@?= (phase /= Allowed))
    when (phase /= Allowed) $ canonicalizePath (home box </> "scope") >>= (@?= denied)
    checkCalls box path target phase
    if phase == Allowed then do
      rowOf t "source" >>= assertBool "the allowed action failed" . notElem "err"
      when (target == Incoming) (git ["symbolic-ref", "--short", "HEAD"] >>= (@?= "side"))
      when (target == Receiver) $ do
        now <- git ["rev-parse", "HEAD"]
        assertBool "no commit" (now /= previous)
        remote >>= (@?= now)
        settled t ["and pushed to origin/main"]
    else do
      unless (target == Receiver && phase `elem` [Initially, Renewed]) $ do
        settled t ["| " <> verb <> " | err"]
        frame <- screen t
        details <- if B.isInfixOf "(D)etails" frame then do
          pages <- C.unlines <$> linesOfDetails t
          send t "d" >> menu t
          return pages
          else return frame
        when (phase == BeforePush) $ do
          now <- git ["rev-parse", "HEAD"]
          git ["rev-parse", "HEAD~1"] >>= (@?= previous)
          assertBool (C.unpack details) (all (`B.isInfixOf` details) ["committed " <> B.take 10 now, "NOT pushed"])
      raw <- plain <$> transcript t
      forM_ ["INCLUDE-CANARY", "SCOPED-SECRET", ".git/modules/sub"] $ \secret ->
        assertBool "the exclusion diagnostic disclosed a setting or destination" (not (secret `B.isInfixOf` raw))
      remote >>= (@?= previous)
      unless (phase == BeforePush) $ do
        snapshot box path >>= assertUnchanged "local repository, index entries and remote" original
        index >>= (@?= bytes)
    send t "q" >> waitExit t >>= (@?= ExitSuccess)

publication :: Sandbox -> Terminal -> When -> Assertion
publication box t phase = do
  preview <- ask t "one tracked change"
  let refused rows = do
        let visible = C.unlines rows
        assertBool (C.unpack visible) (all (`B.isInfixOf` visible) ["refused:", "Nothing to publish."])
        send t "n" >> menu t
  if phase == Initially then refused preview else do
    assertBool (show preview) ("Will be changed (1):" `elem` preview)
    if phase == Renewed then do
      let link = home box </> "scope"
      removeFile link
      createSymbolicLink (sandboxRoot box </> "denied") link
      write (sandboxRoot box) "changed" ""
      send t "u" >> question t >>= refused
    else do
      write (sandboxRoot box) "confirmed" ""
      send t "y" >> menu t

checkCalls :: Sandbox -> FilePath -> Target -> When -> Assertion
checkCalls box path target phase = do
  let root = sandboxRoot box
      probes = root </> "probes"
      child = path </> "sub"
      store = path </> ".git/modules/sub"
      inventory = ["rev-parse", "--local-env-vars"]
  calls <- recordedCalls box
  names <- listDirectory probes
  seen <- forM names $ \name -> do
    raw <- B.readFile (probes </> name)
    case B.split 0 raw of
      state : cwd : explicit : args@(_ : _ : _) | B.null (last args), state `elem` ["before", "blocked"] -> do
        let here = C.unpack cwd
            admin = C.unpack explicit
            blocked = state == "blocked"
            command = init args
            allowed = if command == inventory then [root, scanRoot box] else []
        assertBool (show raw) (here `elem` (allowed ++ [path, child]))
        assertBool (show raw) (admin `elem` ["", path </> ".git", store])
        when blocked $ case target of
          Populated -> assertBool (show raw) (here /= child)
          Inactive -> assertBool (show raw) (admin /= store)
          Admin -> assertBool (show raw) (here /= path)
          Common -> assertBool (show raw) (here /= path)
          _ -> return ()
        return (here, admin, command)
      _ -> assertFailure ("incomplete scoped Git record " ++ show raw)
  sort [(p, args) | Call p args <- calls] @?= sort [(p, args) | (p, _, args) <- seen]
  assertBool "no inventory" (any ((== inventory) . callArguments) calls)
  let writes = sort [op | Call _ (op:_) <- calls, op `elem` ["fetch", "switch", "update-index", "commit", "push"]]
  writes @?= case phase of
    BeforePush -> ["commit"]
    Allowed -> case target of
      Incoming -> ["switch"]
      Receiver -> ["commit", "push"]
      _ -> ["fetch"]
    _ -> []
  when (phase == Allowed && target == Populated) $
    assertBool "no nested Git" (any (\(p, _, args) -> p == child && take 1 args == ["rev-parse"]) seen)
  when (phase == Allowed && target `elem` [Populated, Inactive, Incoming]) $
    assertBool "no explicit submodule settings read"
      (length [() | (p, s, "config":"--list":_) <- seen, p == path, s == store] >= 2)
