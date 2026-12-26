{-# LANGUAGE OverloadedStrings #-}

module PublicationJobs (publicationJobs) where

import Control.Exception (finally)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import System.Directory (createDirectoryLink, doesFileExist)
import System.FilePath ((</>))
import System.Info (os)
import Test.Tasty
import Test.Tasty.HUnit
import Sandbox
import Terminal
import TerminalTests

publicationJobs :: TestTree
publicationJobs = testGroup "publication jobs" $
  [ testCase "one of two receivers advances before rejection" (withSandbox (twoReceivers False))
  , testCase "both receivers advance before a late command failure" (withSandbox (twoReceivers True))
  , testCase "selected receiver remains pending until the local push settles" (withSandbox selectedReceiver)
  , testCase "authentication failure after a commit keeps the commit and the reason" (withSandbox authFailure)
  , testCase "a partial clone cannot fetch during preview, toggle or cancellation" (withSandbox partial)
  , testCase "secret query values stay private across changed push destinations" (withSandbox changedURL)
  ] ++ [testCase ("late receiver " ++ show change) (withSandbox (lateRoute change))
       | change <- [Stable,Redirect,NewAddress]]

twoReceivers :: Bool -> Sandbox -> Assertion
twoReceivers late box = do
  repo <- newRepo box "one"
  let path = repoPath repo
      git = fixtureGit box path
  first <- bareRemote box "first"
  second <- bareRemote box "second"
  forM_ [first,second] $ \dest -> void (git ["config","--add","remote.origin.pushurl",dest])
  if late then installGitWrapper box
    [ "if [ \"$1\" = push ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  echo 'error: late push failure' >&2; exit 72; fi" ]
  else writeHook second "pre-receive" ["echo rejected-second >&2", "exit 1"]
  write path "a" "edit\n"
  old <- git ["rev-parse","HEAD"]
  withProductWindow 15 110 box [] $ \t -> do
    menu t
    void $ ask t "one commit"
    send t "y" >> menu t
    settled t ["Committed, push failed, possible partial updates"]
    let reason = if late then "late push failure" else "rejected-second"
    readDetails t ["push failed, remote state unknown","updates may be partial",reason,"0 commits ahead"]
    git ["rev-parse","HEAD~1"] >>= (@?= old)
    new <- git ["rev-parse","HEAD"]
    fixtureGit box first ["rev-parse","main"] >>= (@?= new)
    if late then fixtureGit box second ["rev-parse","main"] >>= (@?= new)
      else fixtureGitFails box second ["rev-parse","--verify","main"]
    git ["rev-list","--count","origin/main..HEAD"] >>= (@?= "0")
    calls <- recordedCalls box
    [p | Call p ("push":_) <- calls] @?= [path]

selectedReceiver :: Sandbox -> Assertion
selectedReceiver box = do
  sender <- newRepo box "a"
  receiver <- newRepo box "b"
  other <- newRepo box "c"
  let src = repoPath sender
      dst = repoPath receiver
      git = fixtureGit box
      headAt path = git path ["rev-parse","HEAD"]
  void $ git src ["remote","add","peer",dst]
  void $ git src ["push","-q","--set-upstream","peer","main:refs/heads/topic"]
  void $ git src ["config","push.default","upstream"]
  forM_ [sender,receiver,other] $ \repo -> write (repoPath repo) "a" "changed\n"
  previous <- headAt dst
  installGitWrapper box
    [ "if [ \"$1\" = push ] && [ \"${PWD##*/}\" = a ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  \"$root/bin/hold-manual\" || exit $?"
    , "  echo 'error: late local receiver error' >&2; exit 62; fi" ]
  withProductWindow 24 130 box ["--jobs","2"] $ \t -> do
    menu t
    preview <- ask t "held push"
    assertBool (show preview) ("Will be changed (3):" `elem` preview)
    forgetCalls box
    holdCommand box "manual"
    send t "y"
    (held,inside,topic) <- flip finally (releaseCommand box "manual") $ do
      entered <- waitHeld box "manual" 1
      calls <- eventually "independent publication to start" $ do
        quietFor t 5
        observed <- recordedCalls box
        return (if any (\(Call p args) -> p == repoPath other && take 1 args == ["push"]) observed
                then Just observed else Nothing)
      stillHeld box "manual"
      moved <- git dst ["rev-parse","topic"]
      return (entered,calls,moved)
    menu t
    endedByRelease box "manual"
    held @?= [src]
    assertBool "receiver ref did not move" (topic /= previous)
    headAt src >>= (@?= topic)
    [() | Call p (op:_) <- inside, p == dst, op `elem` ["commit","push","update-index"]] @?= []
    calls <- recordedCalls box
    sort [p | Call p ("push":_) <- calls] @?= sort [src,dst,repoPath other]
    forM_ [receiver,other] $ \repo -> do
      new <- headAt (repoPath repo)
      assertBool "independent or receiver action missing" (new /= previous)
      headAt (repoRemote repo) >>= (@?= new)
    settled t ["a | Commit & Push | err","push failed"]
    readDetails t ["remote state unknown","late local receiver error"]

authFailure :: Sandbox -> Assertion
authFailure box = do
  repo <- newRepo box "auth"
  let path = repoPath repo
      marker = sandboxRoot box </> "fill"
  write path "b" "new\n"
  before <- fixtureGit box path ["rev-parse","HEAD"]
  writeProgram (sandboxRoot box </> "bin/deny") [
    "#!/bin/sh", ": > \"$HOME/../fill\""
    , "printf 'protocol=https\\nhost=push.invalid\\nusername=fixture\\n\\n' | git credential fill >/dev/null"
    , "exit 78" ]
  void $ fixtureGit box path ["config","remote.origin.receivepack","deny"]
  withProductWindow 28 120 box ["--debug"] $ \t -> do
    menu t
    void $ ask t "local commit"
    send t "y" >> menu t
    doesFileExist marker >>= (@?= True)
    settled t ["Commit & Push | err","push failed"]
    readDetails t ["credential helper","SSH agent","terminal prompts disabled","push.invalid"]
    fixtureGit box path ["rev-parse","HEAD~1"] >>= (@?= before)
    fixtureGit box (repoRemote repo) ["rev-parse","main"] >>= (@?= before)

partial :: Sandbox -> Assertion
partial box = do
  repo <- newRepo box "seed"
  let target = scanRoot box </> "partial"
      remote = repoRemote repo
      git = fixtureGit box target
      missing = length . filter ("?" `B.isPrefixOf`) . C.lines <$> git ["rev-list","--objects","--all","--missing=print"]
      sent = doesFileExist (sandboxRoot box </> "transport")
  forM_ ["uploadpack.allowFilter","uploadpack.allowAnySHA1InWant"] $ \setting ->
    void $ fixtureGit box remote ["config",setting,"true"]
  void $ fixtureGit box (scanRoot box) ["clone","-q","--no-checkout","--filter=blob:none","file://" ++ remote,target]
  void $ git ["read-tree","HEAD"]
  write target "a" "changed\n"
  writeProgram (sandboxRoot box </> "bin/watched") ["#!/bin/sh", ": > \"$HOME/../transport\"", "exec git upload-pack \"$@\""]
  void $ git ["config","remote.origin.uploadpack","watched"]
  missing >>= (@?= 1)
  withProductOn box [] target ["--no-startup-refresh"] $ \t -> do
    menu t
    void $ ask t "read only"
    missing >>= (@?= 1)
    send t "u" >> waitFor t "Nothing to publish."
    when (os == "linux") (waitAnswered t)
    waitKeyRead t
    send t "n" >> menu t
    sent >>= (@?= False)
    missing >>= (@?= 1)
    refreshes box >>= (@?= [])
  void $ git ["-c","diff.autoRefreshIndex=false","diff","--raw","--numstat","HEAD","--"]
  sent >>= (@?= True)
  missing >>= (@?= 0)

changedURL :: Sandbox -> Assertion
changedURL box = do
  repo <- newRepo box "masked"
  let path = repoPath repo
  write path "a" "edit\n"
  before <- snapshot box path
  installGitWrapper box
    [ "if [ \"$1 $2 $3\" = 'remote get-url --push' ]; then"
    , "  secret=ONE; if [ -e \"$root/change\" ]; then secret=TWO; fi"
    , "  echo \"https://PRIVATE-$secret@fixture.invalid/main?token=TOKEN-$secret\"; exit 0; fi" ]
  withProductWindow 35 120 box ["--debug"] $ \t -> do
    menu t
    preview <- ask t "changed"
    assertBool "sanitized destination missing" (any ("fixture.invalid/main?***" `B.isInfixOf`) preview)
    writeFile (sandboxRoot box </> "change") ""
    send t "y" >> menu t
    readDetails t ["would now go to","fixture.invalid/main?***"]
    raw <- transcript t
    assertBool "secret destination reached PTY" (all (\m -> not (m `B.isInfixOf` raw)) ["PRIVATE-","TOKEN-"])
    snapshot box path >>= assertUnchanged "changed destination" before

data RouteChange = Stable | Redirect | NewAddress deriving (Eq,Show)

-- The second post-commit get-url is the last slow query before push.
-- It can return the exact confirmed text even after a symlink has changed.
-- Record any prohibited launch without writing to the replacement.
lateRoute :: RouteChange -> Sandbox -> Assertion
lateRoute change box = do
  repo <- newRepo box "source"
  let path = repoPath repo
      root = sandboxRoot box
      route = root </> "route"
      origin = repoRemote repo
      mainAt location = fixtureGit box location ["rev-parse","main"]
  other <- bareRemote box "replacement"
  void $ fixtureGit box path ["push","-q",other,"main"]
  createDirectoryLink origin route
  void $ fixtureGit box path ["config","remote.origin.pushurl",route]
  initial <- mainAt path
  mapM mainAt [origin,other] >>= (@?= [initial,initial])
  write path "a" "edit\n"
  let switch = case change of
        Stable -> ":"
        Redirect -> "rm \"$root/route\" && ln -s \"$root/remotes/replacement.git\" \"$root/route\" || exit 92"
        NewAddress -> "\"$root/bin/real-git\" config remote.origin.pushurl \"$root/remotes/replacement.git\" || exit 93"
  installGitWrapper box $
    [ "if [ \"$1\" = commit ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  : > \"$root/committed\"; exit 0; fi"
    , "if [ \"$1 $2 $3\" = 'remote get-url --push' ] && [ -f \"$root/committed\" ]; then"
    , "  echo query >> \"$root/queries\""
    , "  if [ -f \"$root/once\" ]; then"
    , "    " ++ switch
    , "    : > \"$root/trigger\""
    , "  fi; : > \"$root/once\"; fi"
    , "if [ \"$1\" = push ]; then echo push >> \"$root/attempts\"" ] ++
    [ "  exit 94" | change /= Stable ] ++ ["fi"]
  withProductWindow 36 130 box ["--no-startup-refresh"] $ \t -> do
    menu t
    preview <- ask t "keep the commit"
    assertBool "no confirmed push" (any ("y = yes" `B.isInfixOf`) preview)
    send t "y" >> menu t
    doesFileExist (root </> "trigger") >>= (@?= True)
    B.readFile (root </> "queries") >>= (@?= "query\nquery\n")
    now <- mainAt path
    assertBool "no local commit" (now /= initial)
    fixtureGit box path ["rev-parse","HEAD~1"] >>= (@?= initial)
    mainAt other >>= (@?= initial)
    if change == Stable then do
      B.readFile (root </> "attempts") >>= (@?= "push\n")
      mainAt origin >>= (@?= now)
      settled t ["and pushed to origin/main"]
    else do
      mainAt origin >>= (@?= initial)
      doesFileExist (root </> "attempts") >>= (@?= False)
      settled t ["Commit & Push | err","NOT pushed"]
      readDetails t ["committed " <> B.take 10 now,"NOT pushed","destination"]
