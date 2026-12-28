{-# LANGUAGE OverloadedStrings #-}

module PublicationJobs (publicationJobs) where

import Control.Exception (finally)
import Control.Monad (forM_, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import System.Directory (createDirectoryLink, doesFileExist, removePathForcibly)
import System.Exit (ExitCode(..))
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
  , testCase "a job that needs two stores waits for both, and their owners run together" (withSandbox chain)
  , testCase "authentication failure after a commit keeps the commit and the reason" (withSandbox authFailure)
  , testCase "a partial clone cannot fetch during preview, toggle or cancellation" (withSandbox partial)
  , testCase "secret query values stay private across changed push destinations" (withSandbox changedURL)
  , testCase "a terminal that is gone ends the program after its outcomes are said" (withSandbox terminalGone)
  ] ++ [testCase ("late receiver " ++ show change) (withSandbox (lateRoute change))
       | change <- [Stable,Redirect,NewAddress]]
    ++ [testCase ("stale answer: " ++ describe change) (withSandbox (staleAnswer change)) | change <- [minBound ..]]
    ++ [testCase ("late edit: " ++ label) (withSandbox (lateEdit edit)) | (edit, label) <-
           [ (Before, "a clean file changed while the destination is read stops the commit")
           , (Between, "a clean file changed while contents are compared stops the commit")
           , (After, "a clean file changed after the last look stays in a local commit that is not pushed")
           , (Kind, "a confirmed file removed after the last look is not pushed as a change")
           , (Same, "a confirmed file changed again after the last look is published as it is")
           , (Unnamed, "an untracked file that nobody confirmed stays out")
           , (Vanished, "a confirmed untracked file that is gone stops the commit") ]]
    ++ [testCase ("failed index " ++ label) (withSandbox (indexFailure command effect readable))
       | (label, command, effect, readable) <-
           [ ("add without an effect", "--add", Nothing', True), ("add after one of two paths", "--add", Prefix, True)
           , ("add after both paths", "--add", Whole, True), ("add with an unreadable index", "--add", Whole, False)
           , ("cleanup without an effect", "--force-remove", Nothing', True), ("cleanup after both paths", "--force-remove", Whole, True)
           , ("cleanup with an unreadable index", "--force-remove", Whole, False) ]]

data Edit = Before | Between | After | Kind | Same | Unnamed | Vanished deriving Eq

-- | The last look at the files is the last question before the first write. A change that it can see stops the job. One
-- that comes after it can get into the commit, as Git collects the tracked files itself, but not to the receiver.
lateEdit :: Edit -> Sandbox -> Assertion
lateEdit edit box = do
  repo <- newRepo box "source"
  let path = repoPath repo
      root = sandboxRoot box
      git = fixtureGit box path
      looks = "[ \"$3\" = diff ]"
      (query, change) = case edit of
        Before -> ("[ \"$1 $2 $3\" = 'remote get-url --push' ]", "echo late > clean")
        Between -> ("[ \"$1\" = hash-object ]", "echo late > clean")
        After -> (looks, "echo late > clean")
        Kind -> (looks, "rm a")
        Same -> (looks, "echo later > a")
        Unnamed -> (looks, "echo late > stranger")
        Vanished -> (looks, "rm wanted")
      untracked = edit `elem` [Unnamed, Vanished]
      stopped = edit `elem` [Before, Between, Vanished]
      published = edit `elem` [Same, Unnamed]
  write path "clean" "as committed\n"
  write path "picture" "\0one"
  commitAll box path "both"
  void $ git ["push","-q"]
  before <- git ["rev-parse","HEAD"]
  write path "a" "edit\n"
  when untracked $ write path "wanted" "new\n"
  -- Line counts say nothing about a binary file, so Git is asked for its object after the comparison.
  when (edit == Between) $ write path "picture" "\0two"
  installGitWrapper box
    [ "if [ -f \"$root/armed\" ]; then echo \"$*\" >> \"$root/order\"; fi"
    , "if [ -f \"$root/armed\" ] && [ ! -f \"$root/made\" ] && " ++ query ++ "; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  " ++ change ++ " || exit 92; : > \"$root/made\"; exit 0; fi" ]
  withProductWindow 40 130 box ["--no-startup-refresh"] $ \t -> do
    menu t
    void $ ask t "late"
    when untracked $ do
      send t "u" >> waitFor t "untracked files included? y = yes"
      when (os == "linux") (waitAnswered t)
      waitKeyRead t
    writeFile (root </> "armed") ""
    forgetCalls box
    send t "y" >> menu t
    doesFileExist (root </> "made") >>= (@?= True)
    calls <- recordedCalls box
    let made op = length [() | Call _ (word:_) <- calls, word == op]
    (made "commit", made "push") @?= (if stopped then 0 else 1, if published then 1 else 0)
    -- No question may come between the comparison and the first write.
    unless stopped $ do
      order <- C.lines <$> B.readFile (root </> "order")
      let (questions, writes) = break (\call -> any (`B.isPrefixOf` call) ["update-index --add","commit "]) order
      assertBool (C.unpack (C.unlines order)) (not (null writes) && " diff --raw " `B.isInfixOf` B.concat (take 1 (reverse questions)))
    now <- git ["rev-parse","HEAD"]
    remote <- fixtureGit box (repoRemote repo) ["rev-parse","main"]
    remote @?= (if published then now else before)
    if stopped then now @?= before else git ["rev-parse","HEAD~1"] >>= (@?= before)
    unless stopped $ do
      names <- C.lines <$> git ["diff-tree","-r","--name-status","--no-commit-id","HEAD"]
      names @?= case edit of
        After -> ["M\ta","M\tclean"]
        Kind -> ["D\ta"]
        Unnamed -> ["M\ta","A\twanted"]
        _ -> ["M\ta"]
    git ["diff","--cached","--name-only"] >>= (@?= "")
    case edit of
      Same -> git ["show","HEAD:a"] >>= (@?= "later")
      After -> readDetails t ["NOT pushed","not confirmed:","modified      clean","a later Commit & Push would offer this commit as an existing one"]
      Kind -> readDetails t ["NOT pushed","not confirmed:","deleted       a"]
      _ | published -> settled t ["and pushed to origin/main"]
        | otherwise -> settled t ["Commit & Push | err"]

data IndexEffect = Nothing' | Prefix | Whole deriving Eq

-- | The command reads all of its input, really does this much, and then fails. Both views have to say what is staged
-- now, and nothing may write the index again.
indexFailure :: String -> IndexEffect -> Bool -> Sandbox -> Assertion
indexFailure command effect readable box = do
  repo <- newRepo box "source"
  let path = repoPath repo
      root = sandboxRoot box
      git = fixtureGit box path
      adding = command == "--add"
  mapM_ (\name -> write path name "new\n") ["one","two"]
  before <- git ["rev-parse","HEAD"]
  unless adding $ writeHook (path </> ".git") "pre-commit" ["echo refused-by-hook >&2", "exit 1"]
  installGitWrapper box $
    [ "if [ \"$1 $2\" = 'update-index " ++ command ++ "' ]; then"
    , "  printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\"; cat > \"$root/feed\"; : > \"$root/failed\""
    , case effect of
        Nothing' -> "  :"
        Prefix -> "  printf 'one\\0' | \"$root/bin/real-git\" update-index " ++ command ++ " -z --stdin || exit 92"
        Whole -> "  \"$root/bin/real-git\" \"$@\" < \"$root/feed\" || exit 92"
    , "  echo 'error: index command failed late' >&2; exit 73; fi" ] ++
    [ "if [ \"$1\" = ls-files ] && [ -f \"$root/failed\" ]; then echo 'fatal: unread index' >&2; exit 74; fi" | not readable ]
  withProductWindow 40 130 box ["--no-startup-refresh"] $ \t -> do
    menu t
    void $ ask t "with new files"
    send t "u" >> waitFor t "untracked files included? y = yes"
    when (os == "linux") (waitAnswered t)
    waitKeyRead t
    forgetCalls box
    send t "y" >> menu t
    C.readFile (root </> "feed") >>= (@?= "one\0two\0")
    calls <- recordedCalls box
    -- The record keeps no order. One add, and one cleanup only after a commit that failed.
    sort [args | Call _ args@("update-index":_) <- calls] @?=
      [["update-index",way,"-z","--stdin"] | way <- if adding then ["--add"] else ["--add","--force-remove"]]
    length [() | Call _ ("commit":_) <- calls] @?= (if adding then 0 else 1)
    [() | Call _ ("push":_) <- calls] @?= []
    git ["rev-parse","HEAD"] >>= (@?= before)
    staged <- C.lines <$> git ["diff","--cached","--name-only"]
    staged @?= if adding then (case effect of { Nothing' -> []; Prefix -> ["one"]; Whole -> ["one","two"] })
               else (if effect == Whole then [] else ["one","two"])
    frame <- screen t
    page <- B.intercalate "\n" <$> linesOfDetails t
    forM_ [frame,page] $ \view -> do
      let shows' text = assertBool (C.unpack (text <> " missing in\n" <> view)) (text `B.isInfixOf` view)
          -- "staged: one, two" as a claim, "may be staged" as an uncertainty, neither when nothing is.
          claimed = "still staged: " `B.isInfixOf` view || "still there: " `B.isInfixOf` view
          uncertain = "may be staged: one, two" `B.isInfixOf` view
      (claimed,uncertain) @?= (readable && not (null staged), not readable)
      when claimed $ shows' (B.intercalate ", " staged)
      shows' (if adding then "index command failed late" else "refused-by-hook")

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

-- | a1 and a2 are worktrees of one store, and a2 publishes into c. So a2 conflicts with both of the others, which have
-- nothing to do with each other. Joining all three into one group would be safe and would make c wait for a1.
chain :: Sandbox -> Assertion
chain box = do
  first <- newRepo box "a1"
  last' <- newRepo box "c"
  let root = sandboxRoot box
      a1 = repoPath first
      a2 = scanRoot box </> "a2"
      c = repoPath last'
      git = fixtureGit box
      latch name = root </> "wait-" ++ name
      -- Holds for as long as one of the two owners is at work.
      alone = do
        order <- C.lines <$> B.readFile (root </> "order")
        assertBool ("a held owner expired: " ++ show order) (not (any ("expired " `B.isPrefixOf`) order))
        order <$ assertBool ("started beside an owner of its stores: " ++ show order) ("in a2" `notElem` order)
      rowsAre t wanted = eventually ("rows " ++ show wanted) $ do
        quietFor t 5
        _ <- alone
        frame <- screen t
        let matches (number,name,mark) = jobAt frame number name mark
        return (if all matches wanted then Just () else Nothing)
  void $ git a1 ["worktree","add","-q","-b","side",a2,"main"]
  void $ git a1 ["remote","add","peer",c]
  void $ git a1 ["config","push.default","upstream"]
  void $ git a2 ["push","-q","--set-upstream","peer","side:refs/heads/topic"]
  forM_ [a1,a2,c] $ \path -> write path "a" "changed\n"
  topic <- git c ["rev-parse","topic"]
  B.writeFile (root </> "order") ""
  installGitWrapper box
    [ "name=${PWD##*/}"
    , "if [ \"$1\" = commit ]; then"
    , "  echo \"in $name\" >> \"$root/order\""
    , "  n=0; while [ -f \"$root/wait-$name\" ]; do n=$((n+1)); [ $n -lt 1000 ] || { echo \"expired $name\" >> \"$root/order\"; exit 98; }; sleep .02; done"
    , "  if [ \"$name\" != a2 ]; then echo \"released $name\" >> \"$root/order\"; fi"
    , "fi"
    , "if [ \"$1\" = push ]; then \"$root/bin/git-recorder\" \"$@\"; status=$?; echo \"out $name\" >> \"$root/order\"; exit $status; fi" ]
  forM_ ["a1","c"] $ \name -> writeFile (latch name) ""
  withProductWindow 40 130 box ["--jobs","3","--no-startup-refresh"] $ \t -> do
    menu t
    preview <- ask t "chain"
    assertBool (show preview) ("Will be changed (3):" `elem` preview)
    flip finally (mapM_ (removePathForcibly . latch) ["a1","c"]) $ do
      send t "y"
      -- The third slot is free the whole time.
      eventually "both owners inside" $ do
        quietFor t 5
        order <- alone
        return (if sort order == ["in a1","in c"] then Just () else Nothing)
      rowsAre t [("1","a1","run"),("2","a2","wait"),("3","c","run")]
      removePathForcibly (latch "a1")
      rowsAre t [("1","a1","ok"),("2","a2","wait"),("3","c","run")]
      drop 2 <$> alone >>= (@?= ["released a1","out a1"])
      git c ["rev-parse","topic"] >>= (@?= topic)
      removePathForcibly (latch "c")
      menu t
    order <- C.lines <$> B.readFile (root </> "order")
    drop 2 order @?= ["released a1","out a1","released c","out c","in a2","out a2"]
    settled t ["(Q)uit"]
    forM_ [(a1,repoRemote first,"main"),(c,repoRemote last',"main"),(a2,c,"topic")] $ \(path,receiver,branch) -> do
      new <- git path ["rev-parse","HEAD"]
      git receiver ["rev-parse",branch] >>= (@?= new)
      git path ["log","-1","--format=%s"] >>= (@?= "chain")
    git c ["rev-parse","topic"] >>= assertBool "the receiver's branch did not move" . (/= topic)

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

-- The program ignores the hangup, as under nohup, and Git is in the middle of the push when the terminal goes. The push
-- has to finish, nothing may be asked after it, and what is known has to be written somewhere. Systems differ in what
-- fails first, writing the screen or setting the modes.
terminalGone :: Sandbox -> Assertion
terminalGone box = do
  repo <- newRepo box "source"
  program <- productExecutable
  let path = repoPath repo
      environment = productEnvironment box
      report = sandboxRoot box </> "said"
      launch = "stty rows 40 cols 130; trap '' HUP; exec \"$@\" 2> " ++ show report
  requireSafeRepositories box environment (scanRoot box)
  write path "a" "edit\n"
  before <- fixtureGit box (repoRemote repo) ["rev-parse","main"]
  code <- onTerminal environment (sandboxRoot box) "/bin/sh"
    ["-c",launch,"sh",program,"--path",scanRoot box,"--no-startup-refresh"] $ \t -> do
      menu t
      void $ ask t "kept"
      forgetCalls box
      holdCommand box "push"
      flip finally (releaseCommand box "push") $ do
        send t "y"
        void (eventually "the push" $ quietFor t 5 >> (\calls -> if any pushing calls then Just () else Nothing) <$> recordedCalls box)
        closeTerminal t
      waitExit t
  code @?= ExitFailure 1
  now <- fixtureGit box path ["rev-parse","HEAD"]
  fixtureGit box (repoRemote repo) ["rev-parse","main"] >>= (@?= now)
  assertBool "nothing was published" (now /= before)
  said <- B.readFile report
  forM_ ["RepoConductor stops here. It could not ","committed " <> B.take 10 now <> " and pushed to origin/main"] $ \text ->
    assertBool (C.unpack said) (text `B.isInfixOf` said)
  length . filter pushing <$> recordedCalls box >>= (@?= 1)
  where
    pushing (Call _ arguments) = take 1 arguments == ["push"]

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
      readDetails t ["committed " <> B.take 10 now,"NOT pushed",if change == Redirect then "destination" else "settings changed"]

-- | A change that is made while a query is on its way back: Git has given the old answer, and the next Git reads the
-- new state.
data Stale = Untouched | BranchBeforeCommit | TipBeforeCommit | CommitReplaced | TipBeforePush | IncludedAddress
  deriving (Eq, Enum, Bounded)

describe :: Stale -> String
describe change = case change of
  Untouched -> "nothing changes and the commit is published"
  BranchBeforeCommit -> "another branch is checked out before the commit"
  TipBeforeCommit -> "the branch moves before the commit"
  CommitReplaced -> "an outside commit takes the place of the new one"
  TipBeforePush -> "the branch moves before the push"
  IncludedAddress -> "an included file names another receiver"

staleAnswer :: Stale -> Sandbox -> Assertion
staleAnswer change box = do
  repo <- newRepo box "source"
  let path = repoPath repo
      root = sandboxRoot box
      git = fixtureGit box path
      mainAt location = fixtureGit box location ["rev-parse","main"]
      included = path </> ".git/more"
      address place = "[remote \"origin\"]\n\tpushurl = " ++ place ++ "\n"
  other <- bareRemote box "replacement"
  void $ fixtureGit box path ["push","-q",other,"main"]
  writeFile included (address (repoRemote repo))
  void $ git ["config","include.path","more"]
  void $ git ["branch","side"]
  initial <- mainAt path
  -- It has the confirmed parent and touches the confirmed path, so only its origin tells it from the real one.
  write path "a" "edit\n"
  void $ git ["commit","-qam","outside"]
  outside <- mainAt path
  -- This one leaves the confirmed changes as they are, so no comparison of files gives it away.
  silent <- git ["commit-tree","-p",C.unpack initial,"-m","outside",C.unpack initial ++ "^{tree}"]
  void $ git ["reset","-q","--soft",C.unpack initial]
  void $ git ["reset","-q"]
  let real words' = "\"$root/bin/real-git\" " ++ words' ++ " || exit 92"
      moved to = real ("update-ref refs/heads/main " ++ C.unpack to)
      afterCommit condition = "[ -f \"$root/committed\" ] && " ++ condition
      -- Where it happens, whether Git answers first, and what happens.
      (query, answered, action) = case change of
        Untouched -> (afterCommit lastQuery, True, ":")
        BranchBeforeCommit -> ("[ \"$3\" = diff ]", True, real "symbolic-ref HEAD refs/heads/side")
        TipBeforeCommit -> ("[ \"$3\" = diff ]", True, moved silent)
        CommitReplaced -> (afterCommit "[ \"$4\" = 'HEAD^{commit}' ]", False, moved outside)
        TipBeforePush -> (afterCommit lastQuery, True, moved initial)
        IncludedAddress -> (afterCommit lastQuery, True, "cp \"$root/changed\" .git/more || exit 93")
      -- The first of the two is about the reviewed addresses, the second is the last query before the push.
      lastQuery = "[ \"$1 $2 $3\" = 'remote get-url --push' ] && { [ -f \"$root/first\" ] || { : > \"$root/first\"; false; }; }"
  writeFile (root </> "changed") (address other)
  installGitWrapper box
    [ "if [ \"$1\" = commit ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?; : > \"$root/committed\"; exit 0; fi"
    , "if [ -f \"$root/armed\" ] && [ ! -f \"$root/made\" ] && " ++ query ++ "; then"
    , if answered then "  \"$root/bin/git-recorder\" \"$@\" || exit $?" else "  :"
    , "  " ++ action ++ "; : > \"$root/made\""
    , if answered then "  exit 0; fi" else "fi" ]
  withProductWindow 40 130 box ["--no-startup-refresh"] $ \t -> do
    menu t
    preview <- ask t "keep the commit"
    assertBool "no confirmed push" (any ("y = yes" `B.isInfixOf`) preview)
    writeFile (root </> "armed") ""
    forgetCalls box
    send t "y" >> menu t
    doesFileExist (root </> "made") >>= (@?= True)
    calls <- recordedCalls box
    let made op = length [() | Call _ (word:_) <- calls, word == op]
        early = change `elem` [BranchBeforeCommit,TipBeforeCommit]
    made "commit" @?= (if early then 0 else 1)
    made "push" @?= (if change == Untouched then 1 else 0)
    mainAt other >>= (@?= initial)
    git ["rev-parse","side"] >>= (@?= initial)
    now <- mainAt path
    remote <- mainAt (repoRemote repo)
    case change of
      Untouched -> do
        remote @?= now
        git ["rev-parse","HEAD~1"] >>= (@?= initial)
        settled t ["and pushed to origin/main"]
      _ -> do
        remote @?= initial
        settled t ["Commit & Push | err"]
        now @?= case change of
          BranchBeforeCommit -> initial
          TipBeforePush -> initial
          IncludedAddress -> now
          TipBeforeCommit -> silent
          _ -> outside
        shown <- transcript t
        assertBool "an outside commit was taken for the new one" (not (("committed " <> B.take 10 outside) `B.isInfixOf` shown))
        when (change == IncludedAddress) $ git ["rev-parse","HEAD~1"] >>= (@?= initial)
        when (change `elem` [TipBeforePush,IncludedAddress]) $ readDetails t ["NOT pushed","changed during the check"]
