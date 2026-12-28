{-# LANGUAGE OverloadedStrings #-}

-- | Git starts in the selected checkout in every case. The path passed
-- to that command can have a different answer to the exclusion check.
module ScopedOperandTests (scopedOperandTests) where

import Control.Monad (forM_, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import System.Directory (canonicalizePath, createDirectory, doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Fixtures (moveSubmodule, withSubmodule)
import Sandbox
import Terminal
import TerminalTests (ask, linesOfDetails, menu, question, settled, withProductWindow)

data ReadPath = Modules | Binary | LinkTarget | LinkParent deriving (Eq, Show)
data Entry = Regular | Symlink deriving (Eq, Show)
data Phase = BeforeAdd | BeforeCleanup deriving (Eq, Show)

scopedOperandTests :: TestTree
scopedOperandTests = testGroup "scoped operands" $
  [ testCase ("preview " ++ show operand ++ label blocked) (withSandbox (reading operand blocked))
  | operand <- [Modules, Binary, LinkTarget, LinkParent], blocked <- [True, False] ] ++
  [ testCase (show phase ++ " " ++ show entry ++ label blocked) (withSandbox (indexing phase entry blocked))
  | phase <- [BeforeAdd, BeforeCleanup], entry <- [Regular, Symlink], blocked <- [True, False] ]
  where label blocked = if blocked then " refused" else " allowed"

-- Retarget only a fixture link. The file is never edited during the run.
configure :: Sandbox -> FilePath -> IO ()
configure box destination = do
  let neutral = sandboxRoot box </> "unused"
  createDirectory neutral
  createSymbolicLink neutral (home box </> "scope")
  createSymbolicLink destination (sandboxRoot box </> "destination")
  write (home box) ".config/repoconductor/config.toml" "discovery.ignored_paths = ['~/scope']\n"

activate :: String
activate = "rm \"$HOME/scope\" && ln -s \"$root/destination\" \"$HOME/scope\" && : > \"$root/activated\" || exit 92"

-- Record a broken implementation's request instead of touching the operand.
trapAttempt :: String
trapAttempt = "printf '%s\\0' \"$PWD\" \"$@\" > \"$root/attempt\"; exit 93"

checkTrace :: Sandbox -> Assertion
checkTrace box = do
  let root = sandboxRoot box
  doesFileExist (root </> "activated") >>= (@?= True)
  let attempt = root </> "attempt"
  attempted <- doesFileExist attempt
  when attempted (B.readFile attempt >>= assertFailure . ("prohibited Git request " ++) . show)

-- openQuestions only lists regular files. Substitute a symlink after the
-- real binary diff identified one, restoring it before Git compares again.
-- Likewise, wait for a moved submodule to prompt the .gitmodules lookup.
-- Neither comparison sees the substitution. A stale decision cannot be
-- rescued by a different answer from the last diff.
reading :: ReadPath -> Bool -> Sandbox -> Assertion
reading operand blocked box = do
  repo <- newRepo box "source"
  let path = repoPath repo
      root = sandboxRoot box
      outside = root </> "OPERAND-SECRET"
      member = if operand == Modules then ".gitmodules" else "data/picture"
      excluded = if operand `elem` [Modules, LinkTarget] then outside else path </> "data"
      trigger = if operand == Modules then "[ \"$1 $2 $3\" = 'config --get diff.ignoreSubmodules' ]"
                                      else "[ \"$3\" = diff ]"
      linked = operand /= Binary
  if operand == Modules then do
    withSubmodule box path
    moveSubmodule box path
    -- A restored inode has a new ctime. Keep this a real change in
    -- both raw comparisons, independent of Git's timestamp shortcut.
    B.appendFile (path </> ".gitmodules") "\n# fixture\n"
    void (fixtureGit box path ["config", "diff.ignoreSubmodules", "none"])
  else do
    -- The second of two questions is affected. Check the whole feed.
    let both bytes = forM_ ["alpha", member] (\name -> write path name bytes)
    both "\0old"
    commitAll box path "two binary files"
    both "\0different length"
  content <- B.readFile (path </> member)
  write outside "copy" content
  configure box (if blocked then excluded else root </> "unused")
  original <- snapshot box path
  index <- B.readFile (path </> ".git/index")
  installGitWrapper box $
    [ "case $1 in update-index|commit|push) " ++ trapAttempt ++ ";; esac"
    , "operand=" ++ member
    , "if [ ! -f \"$root/activated\" ] && " ++ trigger ++ "; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?" ]
    ++ [ "  mv \"$operand\" \"$root/saved\" && ln -s \"$root/OPERAND-SECRET/copy\" \"$operand\" || exit 90" | linked ]
    ++ [ "  " ++ activate, "  exit 0; fi"
       , "if [ \"$3\" = diff ] && [ -f \"$root/activated\" ]; then"
       , "  rm \"$HOME/scope\" && ln -s \"$root/unused\" \"$HOME/scope\" || exit 91" ]
    ++ [ "  rm \"$operand\" && mv \"$root/saved\" \"$operand\" || exit 94" | linked ]
    ++ [ "  : > \"$root/restored\"; fi"
       , "if [ \"$1\" = hash-object ] || [ \"$1 $2 $3 $4\" = 'config -z --file .gitmodules' ]; then" ]
    ++ [ "  " ++ trapAttempt | blocked ]
    ++ [ "  [ -f \"$root/activated\" ] && [ ! -f \"$root/restored\" ] || exit 95"
       , "  if [ \"$1\" = hash-object ]; then"
       , "    cat > \"$root/paths\" || exit 96"
       , "    exec \"$root/bin/git-recorder\" \"$@\" < \"$root/paths\"; fi"
       , "fi" ]
  forgetCalls box
  withProductWindow 40 150 box ["--no-startup-refresh", "--debug"] $ \t -> do
    menu t
    preview <- C.unlines <$> ask t "read operands"
    checkTrace box
    doesFileExist (root </> "restored") >>= (@?= True)
    calls <- recordedCalls box
    let queried args = if operand == Modules then take 4 args == ["config", "-z", "--file", ".gitmodules"]
                                             else args == ["hash-object", "--stdin-paths"]
    [p | Call p args <- calls, queried args] @?= [path | not blocked]
    if blocked then do
      assertBool (C.unpack preview) (all (`B.isInfixOf` preview) ["refused:", "discovery exclusions", "Nothing to publish."])
      assertBool "a resolved path was displayed" (not ("OPERAND-SECRET" `B.isInfixOf` preview))
    else do
      assertBool (C.unpack preview) (all (`B.isInfixOf` preview)
        ["Will be changed (1):", if operand == Modules then "sub" else "data/picture"])
      unless (operand == Modules) $ B.readFile (root </> "paths") >>= (@?= "\"alpha\"\n\"data/picture\"\n")
    send t "n" >> menu t
    send t "q" >> waitExit t >>= (@?= ExitSuccess)
  snapshot box path >>= assertUnchanged "preview, cancellation and remote" original
  B.readFile (path </> ".git/index") >>= (@?= index)
  B.readFile (outside </> "copy") >>= (@?= content)

-- For an index operation a symlink is itself the entry. Excluding its
-- containing directory vetoes the entire feed, even the first path.
-- Excluding only its destination allows both the add and the cleanup.
indexing :: Phase -> Entry -> Bool -> Sandbox -> Assertion
indexing phase entry blocked box = do
  repo <- newRepo box "source"
  let path = repoPath repo
      root = sandboxRoot box
      dataDir = path </> "data"
      outside = root </> "OPERAND-SECRET"
      destination = if blocked then dataDir else outside
      git = fixtureGit box path
      refs = mapM (\p -> fixtureGit box p ["show-ref"]) [path, repoRemote repo]
      noAdd = blocked && phase == BeforeAdd
      noCleanup = blocked && phase == BeforeCleanup
      trigger = case phase of
        BeforeAdd -> "[ \"$3\" = diff ]"
        BeforeCleanup -> "[ -f \"$root/rejected\" ] && [ \"$4\" = 'HEAD^{commit}' ]"
  write path "alpha" "first\n"
  write outside "target" "untouched\n"
  createDirectory dataDir
  case entry of
    Regular -> write dataDir "new" "second\n"
    Symlink -> createSymbolicLink (outside </> "target") (dataDir </> "new")
  configure box destination
  writeHook (path </> ".git") "pre-commit"
    [ "\"$HOME/../bin/real-git\" ls-files --stage -- data/new > \"$HOME/../staged\" || exit 98"
    , ": > \"$HOME/../rejected\"", "echo fixture-commit-refused >&2", "exit 1" ]
  original <- refs
  index <- B.readFile (path </> ".git/index")
  installGitWrapper box $
    [ "case $1 in push) " ++ trapAttempt ++ ";; esac" ]
    ++ [ "case $1 in update-index|commit) " ++ trapAttempt ++ ";; esac" | noAdd ]
    ++ [ "if [ \"$1 $2\" = 'update-index --force-remove' ]; then " ++ trapAttempt ++ "; fi" | noCleanup ]
    ++ [ "if [ -f \"$root/confirmed\" ] && [ ! -f \"$root/activated\" ] && " ++ trigger ++ "; then"
       , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
       , "  " ++ activate, "  exit 0; fi"
       , "if [ \"$1\" = update-index ]; then"
       , "  cat > \"$root/feed-$2\" || exit 96"
       , "  exec \"$root/bin/git-recorder\" \"$@\" < \"$root/feed-$2\"; fi" ]
  withProductWindow 40 150 box ["--no-startup-refresh", "--debug"] $ \t -> do
    menu t
    void (ask t "add operands")
    send t "u"
    inclusion <- C.unlines <$> question t
    assertBool (C.unpack inclusion) (all (`B.isInfixOf` inclusion) ["untracked files included? y = yes", "alpha", "data/new"])
    forgetCalls box
    write root "confirmed" ""
    send t "y" >> menu t
    checkTrace box
    canonicalizePath (home box </> "scope") >>= (@?= destination)
    calls <- recordedCalls box
    let updates = [args | Call _ args@("update-index":_) <- calls]
        operations = ["--add" | not noAdd] ++ ["--force-remove" | not blocked]
    length updates @?= length operations
    forM_ operations $ \operation -> do
      assertBool (show calls) (["update-index", operation, "-z", "--stdin"] `elem` updates)
      B.readFile (root </> "feed-" ++ C.unpack operation) >>= (@?= "alpha\0data/new\0")
    [p | Call p ("commit":_) <- calls] @?= [path | not noAdd]
    [p | Call p ("push":_) <- calls] @?= []
    doesFileExist (root </> "rejected") >>= (@?= not noAdd)
    settled t ["Commit & Push | err"]
    frame <- screen t
    evidence <- if "(D)etails" `B.isInfixOf` frame then do
      pages <- C.unlines <$> linesOfDetails t
      send t "d" >> menu t
      return (frame <> pages)
      else return frame
    let expect text = assertBool (C.unpack evidence) (text `B.isInfixOf` evidence)
    when blocked (expect "discovery exclusions")
    if noAdd then B.readFile (path </> ".git/index") >>= (@?= index) else do
      expect "fixture-commit-refused"
      staged <- B.readFile (root </> "staged")
      let mode = if entry == Regular then "100644 " else "120000 "
      assertBool (show staged) (mode `B.isPrefixOf` staged && " 0\tdata/new\n" `B.isSuffixOf` staged)
    when noCleanup $ mapM_ expect ["index state uncertain", "may still be staged: alpha, data/new"]
    send t "q" >> waitExit t >>= (@?= ExitSuccess)
  refs >>= (@?= original)
  git ["diff", "--cached", "--name-only"] >>= (@?= (if noCleanup then "alpha\ndata/new" else ""))
  B.readFile (outside </> "target") >>= (@?= "untouched\n")
