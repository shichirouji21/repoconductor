{-# LANGUAGE OverloadedStrings #-}

-- | What Git starts for submodules, and with which settings.
--
-- The selected repository "copy" has three stores below it: "sub" is checked out, "deep" is a submodule of it, and
-- "gone" has been deinitialized. All of them get new commits, and an ordinary Fetch goes to all of them. Every transport
-- is Git's own upload-pack for a local path behind a recorder. The SSH commands named here are never started.
module TransportTests (transportTests, reachTests) where

import Control.Monad (forM, forM_, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (nub, sort)
import System.Directory (doesDirectoryExist, doesFileExist, removePathForcibly, renameDirectory)
import System.FilePath ((</>))
import AuthTests (dashboard)
import qualified Dashboard as Action
import GitReach (Store(..), reached)
import Sandbox
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

data Expected
  = Contacted [(ByteString, ByteString)]  -- ^ each transport and the SSH command it was given
  | Refused [ByteString]                  -- ^ nothing is started, and the report says this
  | Partly [ByteString] [(ByteString, ByteString)] [ByteString]  -- ^ it says this, these are contacted, these move

data Arm = Arm String ByteString (Sandbox -> Tree -> IO [(String, String)]) Expected

transportTests :: TestTree
transportTests = testGroup "submodule transports" [testCase name (withSandbox (run key set expected)) | Arm name key set expected <- arms]

-- | What Git 2.56.1 and Apple's Git 2.50.1 contacted when they were asked, with a transport that noted it. T is the
-- selected repository, S a submodule, N one inside it, and G one that is not checked out any more.
reachTests :: TestTree
reachTests = testGroup "submodules that Git contacts"
  [ testCase "as measured for each setting" $
      forM_ measured $ \(top, sub, fetched, pulled) -> do
        (top, sub, contacted Action.Fetch top sub) @?= (top, sub, fetched)
        (top, sub, contacted Action.Pull top sub) @?= (top, sub, pulled)
  , testCase "a checkout contacts nobody but the remote of a partial clone" $ do
      let there extra = concatMap places (reached (Action.Switch "x") (Store ["/t"] (Just [(recurse, yes)])) [Store ["/t/modules/s"] extra])
      there (Just [("core.sshcommand", Just "own")]) @?= []
      there (Just [("remote.origin.promisor", yes)]) @?= ["/t/modules/s"]
      there (Just [("extensions.partialclone", Just "origin")]) @?= ["/t/modules/s"]
      -- Nobody knows what this one is.
      there Nothing @?= ["/t/modules/s"]
  , testCase "settings that cannot be read keep Git out of nothing" $ do
      let at top sub = concatMap places (reached Action.Fetch (Store ["/t"] top) [Store ["/t/modules/s"] sub, Store ["/t/modules/s/modules/n"] (Just [])])
          all' = ["/t/modules/s", "/t/modules/s/modules/n"]
      at (Just []) Nothing @?= all'
      at (Just []) (Just [(fetch, no)]) @?= ["/t/modules/s"]
      at (Just [(fetch, no)]) Nothing @?= []
      at (Just [(child, no)]) Nothing @?= []
      at Nothing (Just []) @?= all'
  , testCase "a name or place that is not certain counts as contacted" $ do
      let names top found = concatMap places (reached Action.Fetch (Store ["/t/worktrees/w", "/t"] (Just top)) [Store [place] (Just []) | place <- found])
          off name = ("submodule." <> name <> ".fetchrecursesubmodules", no)
      names [off "a"] ["/t/modules/a", "/t/modules/A", "/t/modules/a/b", "/t/worktrees/w/modules/a", "/elsewhere/a"] @?=
        ["/t/modules/A", "/t/modules/a/b", "/elsewhere/a"]
      names [off "a/b"] ["/t/modules/a/b", "/t/modules/a/b/modules/c", "/t/modules/a/bc"] @?= ["/t/modules/a/bc"]
      names [off "\195\164"] ["/t/modules/\228"] @?= ["/t/modules/\228"]
      names [(fetch, no)] ["/t/modules/a", "/elsewhere/a"] @?= []
      forM_ ["", "0", "False", "NO", "off"] $ \value -> names [(fetch, Just value)] ["/t/modules/a"] @?= []
      forM_ [Nothing, Just "1", Just "on-demand", Just "-1", Just "NaN", Just "\xff"] $ \value -> names [(fetch, value)] ["/t/modules/a"] @?= ["/t/modules/a"]
  ]
  where
    fetch = "fetch.recursesubmodules"; recurse = "submodule.recurse"; child = "submodule.s.fetchrecursesubmodules"
    yes = Just "true"; no = Just "false"
    contacted action top sub = concat
      [name | Store (place : _) _ <- reached action (Store ["/t"] (Just top)) [Store ["/t/modules/s"] (Just sub), Store ["/t/modules/s/modules/n"] (Just []), Store ["/t/modules/g"] (Just [])]
            , Just name <- [lookup place [("/t/modules/s", "S"), ("/t/modules/s/modules/n", "N"), ("/t/modules/g", "G")]]] :: String
    measured =
      [ ([], [], "SNG", "SNG"), ([(fetch, no)], [], "", ""), ([(recurse, no)], [], "", ""), ([(fetch, Just "on-demand")], [], "SNG", "SNG")
      , ([(fetch, no), (recurse, yes)], [], "", "SNG"), ([(recurse, yes), (fetch, no)], [], "", "SNG")
      , ([(fetch, yes), (recurse, no)], [], "SNG", "SNG"), ([(recurse, no), (fetch, yes)], [], "SNG", "SNG")
      , ([(child, no)], [], "G", "G"), ([(fetch, yes), (child, no)], [], "SNG", "SNG"), ([(fetch, Just "on-demand"), (child, no)], [], "SNG", "SNG")
      , ([(fetch, no), (child, yes)], [], "", ""), ([(recurse, yes), (child, no)], [], "SNG", "SNG")
      , ([], [(fetch, no)], "SG", "SG"), ([(fetch, yes)], [(fetch, no)], "SNG", "SNG"), ([], [(recurse, no)], "SG", "SG")
      , ([(recurse, yes)], [(fetch, no)], "SNG", "SNG") ]

supplied, own, asking :: ByteString
supplied = "ssh -oBatchMode=yes"
own = "own-transport --key"
asking = "own-transport -o BatchMode=no"

everywhere :: ByteString -> Expected
everywhere command = Contacted [(name, command) | name <- ["copy","deep","gone","sub"]]

arms :: [Arm]
arms =
  [ Arm "without a command of their own, all of them get the default" "f" (\_ _ -> return []) (everywhere supplied)
  , Arm "a command of the submodule is left alone" "f" (command "sub" own) (everywhere "none")
  , Arm "a command of the submodule is left alone by Pull" "p" (command "sub" own) (everywhere "none")
  , Arm "a command of a nested submodule is left alone" "f" (command "deep" own) (everywhere "none")
  , Arm "a command of a deinitialized submodule is left alone" "f" (command "gone" own) (everywhere "none")
  , Arm "a command of a submodule whose store lies elsewhere is left alone" "f" (both (command "deep" own) moved) (everywhere "none")
  , Arm "another kind of SSH program in the submodule is left alone" "f" (setting "sub" "ssh.variant" "simple") (everywhere "none")
  , Arm "a command that only a condition gives to the submodule is left alone" "f" conditional (everywhere "none")
  , Arm "a command of the selected repository stays its own" "f" (command "copy" own) (everywhere "none")
  , Arm "a command from the environment counts everywhere, as in Git" "f"
      (\box tree -> command "sub" own box tree >> return [("GIT_SSH_COMMAND", "from-outside -oBatchMode=yes")]) (everywhere "from-outside -oBatchMode=yes")
  , Arm "a command of the submodule that asks for prompts is refused" "f" (command "sub" asking) (Refused prompting)
  , Arm "a command of a deinitialized submodule that asks for prompts is refused by Pull" "p" (command "gone" asking) (Refused prompting)
  , Arm "a submodule that is never fetched does not stop a Fetch" "f"
      (both (command "sub" asking) (setting "copy" "fetch.recurseSubmodules" "false")) (Contacted [("copy", supplied)])
  , Arm "a submodule that is switched off by itself does not stop a Fetch" "f"
      (both (command "sub" asking) (setting "copy" "submodule.sub.fetchRecurseSubmodules" "false")) (Contacted [("copy", supplied), ("gone", supplied)])
  -- Git goes by the .gitmodules of the commit that it fetches. Nobody knows that one before.
  , Arm "what .gitmodules says now does not vouch for a submodule" "f" (both (command "sub" asking) offInFile) (Refused prompting)
  , Arm "a Pull that updates submodules reaches them although Fetch does not" "p"
      (both (command "sub" asking) (both (setting "copy" "submodule.recurse" "true") (setting "copy" "fetch.recurseSubmodules" "false"))) (Refused prompting)
  , Arm "a command that appears while the submodule is asked is not overridden" "f" (late "sub") (Refused ["Not started. Git settings changed during the check"])
  , Arm "a command that appears while the next submodule is asked is not overridden" "f" (late "deep") (Refused ["Could not start: Git settings changed during the check"])
  , Arm "a Pull that updates its own submodules supplies the default" "p" updating (everywhere supplied)
  , Arm "a Pull that updates submodules leaves the command of one of them alone" "p" (both updating (command "gone" own)) (everywhere "none")
  -- A new commit could turn it into a submodule, and only then would Git go by its settings.
  , Arm "a repository of someone else in the working tree is not asked, and nothing is supplied" "p" (both updating (stranger "other")) (everywhere "none")
  , Arm "a repository of someone else inside a submodule is not asked, and nothing is supplied" "p" (both updating (stranger "sub/other")) (everywhere "none")
  , Arm "another working tree of a submodule is not the submodule, and nothing is supplied" "p" (both updating second) (everywhere "none")
  , Arm "a submodule that cannot be read stops a Fetch that could go there" "f" (unreadable "gone") (Refused ["Not started. A submodule: Cannot verify the files with Git's settings"])
  , Arm "a submodule that cannot be read does not stop a Fetch that never goes there" "f"
      (both (unreadable "gone") (setting "copy" "fetch.recurseSubmodules" "false")) (Contacted [("copy", supplied)])
  , Arm "a submodule that cannot be read stops a Pull that updates submodules" "p"
      (both updating (both (unreadable "gone") (setting "copy" "fetch.recurseSubmodules" "false")))
      (Refused ["Not started. A submodule: Cannot verify the files with Git's settings"])
  , Arm "a credential helper of the submodule works" "f" (both (needs "sub") (setting "sub" "credential.helper" helper)) (everywhere supplied)
  , Arm "a submodule without credentials fails without a prompt, and the rest is kept" "f" (needs "sub")
      (Partly ["terminal prompts disabled", "credential helper"] [("copy", supplied), ("gone", supplied), ("sub", supplied)] ["copy", "gone"])
  , Arm "ordinary and empty files beside the stores do not stop a Fetch" "f" (\_ tree -> do
      B.writeFile (tops tree </> ".git/modules/.DS_Store") "ordinary\n"
      B.writeFile (tops tree </> ".git/modules/empty") ""
      return []) (everywhere supplied)
  ]
  where
    prompting = ["Not started. A submodule: The SSH command requests interactive input"]
    helper = "!printf 'username=fixture\\npassword=made-up\\n'; :"
    both one other box tree = (++) <$> one box tree <*> other box tree
    command name = setting name "core.sshCommand" . C.unpack
    needs name box _ = [] <$ writeFile (sandboxRoot box </> "needs-" ++ name) ""

-- This Pull runs git submodule. Some Gits look for it beside the link through which the tests start them.
updating :: Sandbox -> Tree -> IO [(String, String)]
updating box tree = do
  _ <- setting "copy" "submodule.recurse" "true" box tree
  programs <- fixtureGit box (tops tree) ["--exec-path"]
  return [("GIT_EXEC_PATH", C.unpack programs)]

-- If anybody asked it, the job would be refused.
stranger :: FilePath -> Sandbox -> Tree -> IO [(String, String)]
stranger place box tree = do
  let other = tops tree </> place
  _ <- fixtureGit box (tops tree) ["init", "-q", other]
  [] <$ fixtureGit box other ["config", "core.sshCommand", C.unpack asking]

second, moved :: Sandbox -> Tree -> IO [(String, String)]
second box tree = [] <$ fixtureGit box (tops tree </> "sub") ["worktree", "add", "-q", "--detach", tops tree </> "again"]

unreadable :: ByteString -> Sandbox -> Tree -> IO [(String, String)]
unreadable name _ tree = [] <$ B.appendFile (storeOf tree name </> "config") "[broken\n"

setting :: ByteString -> String -> String -> Sandbox -> Tree -> IO [(String, String)]
setting name key value box tree = [] <$ fixtureGit box (tops tree) ["config", "--file", storeOf tree name </> "config", key, value]

-- What Git includes only for one store, from the user's own file.
condition :: Sandbox -> Tree -> IO FilePath
condition box tree = do
  let included = sandboxRoot box </> "included"
  B.appendFile (sandboxRoot box </> "gitconfig") $ C.pack $ unlines
    ["[includeIf \"gitdir:" ++ storeOf tree "sub" ++ "\"]", "\tpath = " ++ included]
  return included

conditional, offInFile :: Sandbox -> Tree -> IO [(String, String)]
conditional box tree = do
  included <- condition box tree
  B.writeFile included ("[core]\n\tsshCommand = " <> own <> "\n")
  return []
offInFile box tree = [] <$ fixtureGit box (tops tree) ["config", "--file", ".gitmodules", "submodule.sub.fetchRecurseSubmodules", "false"]

-- The nested submodule keeps its data in a place of its own, and only its pointer leads there.
moved box tree = do
  let store = outside box
      work = tops tree </> "sub/deep"
  renameDirectory (storeOf tree "deep") store
  _ <- fixtureGit box (tops tree) ["config", "--file", store </> "config", "core.worktree", work]
  [] <$ writeFile (work </> ".git") ("gitdir: " ++ store ++ "\n")

outside :: Sandbox -> FilePath
outside box = sandboxRoot box </> "outside"

-- Only the submodule names this file. It does not exist until the settings of the given store have been answered for the
-- second time. The submodule itself has been settled by then if the other one comes after it.
late :: ByteString -> Sandbox -> Tree -> IO [(String, String)]
late during box tree = do
  let included = sandboxRoot box </> "included"
  _ <- setting "sub" "include.path" included box tree
  installGitWrapper box
    [ "if [ \"${GIT_DIR-}\" = '" ++ storeOf tree during ++ "' ] && [ \"$1 $2\" = 'config --list' ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\"; status=$?; echo asked >> \"$root/listed\""
    , "  [ \"$(grep -c asked \"$root/listed\")\" -lt 2 ] || printf '[core]\\n\\tsshCommand = " ++ C.unpack own ++ "\\n' > '" ++ included ++ "'"
    , "  exit \"$status\"", "fi" ]
  return []

data Tree = Tree { tops :: FilePath, stores :: [(ByteString, FilePath)], incoming :: [(ByteString, ByteString)] }

storeOf :: Tree -> ByteString -> FilePath
storeOf tree name = maybe (error "no such store") id (lookup name (stores tree))

plant :: Sandbox -> IO Tree
plant box = do
  [deep, library, old, copy] <- mapM (newRepo box) ["deep", "library", "old", "copy"]
  [seedDeep, seedLibrary, seedOld] <- forM [(deep, "deep"), (library, "library"), (old, "old")] $ \(repo, name) -> newClone box repo ("seed-" ++ name)
  git seedLibrary ["submodule", "--quiet", "add", repoRemote deep, "deep"]
  commitAll box seedLibrary "nested" >> git seedLibrary ["push", "-q"]
  mapM_ (removePathForcibly . repoPath) [deep, library, old]
  let top = repoPath copy
  git top ["submodule", "--quiet", "add", repoRemote library, "sub"]
  git top ["submodule", "--quiet", "add", repoRemote old, "gone"]
  git top ["submodule", "--quiet", "update", "--init", "--recursive"]
  commitAll box top "submodules" >> git top ["push", "-q"]
  git top ["submodule", "--quiet", "deinit", "-f", "--", "gone"]
  seed <- newClone box copy "seed-copy"
  newDeep <- grown seedDeep []
  newLibrary <- grown seedLibrary [("deep", newDeep)]
  newOld <- grown seedOld []
  newCopy <- grown seed [("sub", newLibrary), ("gone", newOld)]
  let modules = top </> ".git/modules"
      located = [("copy", top </> ".git"), ("sub", modules </> "sub"), ("deep", modules </> "sub/modules/deep"), ("gone", modules </> "gone")]
  writeProgram (sandboxRoot box </> "bin/transport")
    [ "#!/bin/sh", "name=$1; shift", "echo \"$name ${GIT_SSH_COMMAND-none}\" >> \"$AUTH_ROOT/transports\""
    , "if [ -f \"$AUTH_ROOT/needs-$name\" ]; then"
    , "  printf 'protocol=https\\nhost=%s.invalid\\nusername=fixture\\n\\n' \"$name\" | \"$AUTH_ROOT/bin/real-git\" credential fill > /dev/null || exit 78"
    , "fi", "exec \"$AUTH_ROOT/bin/real-git\" upload-pack \"$@\"" ]
  forM_ located $ \(name, place) -> do
    doesFileExist (place </> "HEAD") >>= assertBool ("no store for " ++ C.unpack name)
    git top ["config", "--file", place </> "config", "remote.origin.uploadpack", "'" ++ sandboxRoot box </> "bin/transport" ++ "' " ++ C.unpack name]
  return (Tree top located [("copy", newCopy), ("sub", newLibrary), ("deep", newDeep), ("gone", newOld)])
  where
    git path = void . fixtureGit box path
    grown path links = do
      write path "a" "new\n"
      git path ["add", "a"]
      forM_ links $ \(name, new) -> git path ["update-index", "--cacheinfo", "160000", C.unpack new, name]
      git path ["commit", "-q", "-m", "new"]
      git path ["push", "-q", "--recurse-submodules=no"]
      fixtureGit box path ["rev-parse", "HEAD"]

run :: ByteString -> (Sandbox -> Tree -> IO [(String, String)]) -> Expected -> Sandbox -> Assertion
run key set expected box = do
  tree <- plant box
  -- Read from the files, because Git does not answer for a store with broken settings.
  let tip place = do
        there <- doesDirectoryExist place
        let store = if there then place else outside box
            name = "refs/remotes/origin/main"
        loose <- doesFileExist (store </> name)
        if loose then C.takeWhile (/= '\n') <$> B.readFile (store </> name) else do
          entries <- map C.words . C.lines <$> B.readFile (store </> "packed-refs")
          case [value | [value, ref] <- entries, ref == C.pack name] of
            [value] -> return value
            _ -> assertFailure "no tracking branch in a store"
      transports = do
        let file = sandboxRoot box </> "transports"
        there <- doesFileExist file
        if there then map (fmap (B.drop 1) . C.break (== ' ')) . sort . nub . C.lines <$> B.readFile file else return []
  before <- forM (stores tree) (tip . snd)
  extra <- set box tree
  dashboard box extra ["--debug"] $ \t -> do
    act t key
    row <- rowOf t "copy"
    seen <- transports
    let judge failed report contacted moving = do
          seen @?= sort contacted
          frame <- screen t
          assertBool (C.unpack frame) (("err" `elem` row) == failed)
          () <- report
          forM_ (zip (stores tree) before) $ \((name, place), old) -> do
            now <- tip place
            (name, now) @?= (name, if name `elem` moving then maybe "" id (lookup name (incoming tree)) else old)
    case expected of
      Contacted contacted -> judge False (return ()) contacted (map fst contacted)
      Partly said contacted moving -> judge True (readDetails t said >> send t "d" >> menu t) contacted moving
      Refused said -> do
        judge True (settled t said) [] []
        raw <- transcript t
        when ("own-transport" `B.isInfixOf` raw || C.pack (storeOf tree "sub") `B.isInfixOf` raw) (assertFailure "a setting or a private path was shown")
        send t "u" >> menu t
        -- Looking stays possible.
        rowOf t "copy" >>= assertBool "no status after the refusal" . any (`elem` ["ok", "changed"])
