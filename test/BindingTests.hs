{-# LANGUAGE OverloadedStrings #-}

module BindingTests (bindingTests, admissionTests) where

import Control.Concurrent.Async (cancel, wait, waitCatch, withAsync)
import Control.Concurrent (yield)
import Control.Concurrent.MVar
import Control.Exception (finally, throwIO)
import Control.Monad (forM, forM_, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Either (isLeft)
import Data.IORef
import Data.List (sort)
import qualified Data.Set as Set
import System.Directory
import System.FilePath ((</>))
import GHC.Clock (getMonotonicTime)
import System.Info (os)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit
import Capture (LostChild(..))
import Concurrency (Job(..), runBatch, runExclusive)
import Fixtures (moveSubmodule, withSubmodule)
import GitBinding (pathReply)
import Sandbox
import Terminal
import TerminalTests

admissionTests :: TestTree
admissionTests = testGroup "Git admission"
  [ testCase "one LF terminator, literal paths and no partial replies" $ do
      forM_ ["","\n",".git","\0\n","ab\0cd\n"] $ \bad ->
        assertBool "invalid path" (isLeft (pathReply bad))
      forM_ [".git","a\n\n/\xff","../trailing space ","end\n"] $ \path ->
        pathReply (path <> "\n") @?= Right path
  , testCase "a waiting two-store job does not block the other store" $ do
      release <- newEmptyMVar
      ready <- newEmptyMVar
      first <- newEmptyMVar
      live <- newIORef (Set.empty :: Set.Set Char)
      let job key primary claims body = (key,Just primary,Set.fromList claims,body)
          start k = atomicModifyIORef' live (\ks -> (Set.insert k ks,()))
          done k _ = atomicModifyIORef' live (\ks -> (Set.delete k ks,()))
          jobs = [job 'a' 1 [1::Int] (putMVar first () >> takeMVar release >> fail "one path failed"),
                  job 'b' 1 [1,2] (return 'B'),
                  job 'c' 2 [2] (putMVar ready () >> takeMVar release >> return 'C')]
      withAsync (runExclusive 2 jobs start done) $ \batch -> do
        timeout 2000000 (takeMVar first >> takeMVar ready) >>= (@?= Just ())
        readIORef live >>= (@?= Set.fromList "ac")
        putMVar release ()
        putMVar release ()
        outcomes <- wait batch
        map fst outcomes @?= "abc"
        map snd (drop 1 outcomes) @?= [Right 'B',Right 'C']
        assertBool "the failure vanished" (any (isLeft . snd) (take 1 outcomes))
      readIORef live >>= (@?= Set.empty)
  , testCase "a job that cannot be settled ends the batch, and every job still has an outcome" $
      forM_ [False,True] $ \thrown -> do
        gate <- newEmptyMVar :: IO (MVar ())
        busy <- newEmptyMVar
        begun <- newIORef []
        let said started = return (if started then "stopped" else "never" :: String)
            job key claim work = Job key (Just claim) (Set.singleton claim) work said
            lose | thrown = throwIO (LostChild "is unsure" Nothing)
                 | otherwise = return ("lost",Just "is unsure")
            jobs = [ job 'a' 1 (return ("done",Nothing)), job 'b' (2::Int) (takeMVar busy >> lose), job 'c' 2 (return ("sibling",Nothing))
                   , job 'd' 3 (putMVar busy () >> takeMVar gate >> return ("late",Nothing)), job 'e' 4 (return ("fifth",Nothing)) ]
        (outcomes,reasons) <- maybe (assertFailure "the batch did not end") return =<< timeout 5000000
          (runBatch 2 jobs (\key -> atomicModifyIORef' begun (\keys -> (key:keys,()))) (\_ _ -> return ()))
        outcomes @?= [('a',Right "done"),('b',Right (if thrown then "stopped" else "lost")),('c',Right "never"),('d',Right "stopped"),('e',Right "never")]
        reasons @?= ["is unsure"]
        -- Each job reports its own start, and b runs beside a and d, so its place is open.
        sort <$> readIORef begun >>= (@?= "abd")
  , testCase "a job that ends while the batch is being stopped keeps its outcome" $ do
      -- The second one waits until the first has ended, and gives its reason while the end of the first is still being
      -- shown. That takes a while here, and an interruption could come at any point of it.
      results <- forM [1..5::Int] $ \_ -> do
        ended <- newEmptyMVar
        let job key work = Job key (Just key) (Set.singleton key) work (\started -> return (if started then "stopped" else "never"))
            working begun = yield >> getMonotonicTime >>= \now -> when (now - begun < 0.05) (working begun)
        fst <$> runBatch 2 [ job 'a' (return ("done" :: String,Nothing)), job 'b' (takeMVar ended >> return ("lost",Just "is unsure"))
                           , job 'c' (return ("never started",Nothing)) ]
          (const (return ())) (\key _ -> when (key == 'a') $ putMVar ended () >> getMonotonicTime >>= working)
      forM_ results (@?= [('a',Right "done"),('b',Right "lost"),('c',Right "never")])
  , testCase "interrupting a batch stops admission before cleanup and permits fresh work" $ do
      ready <- newEmptyMVar
      gate <- newEmptyMVar :: IO (MVar ())
      launched <- newIORef []
      let jobs = [(n,Just n,Set.singleton n,putMVar ready () >> takeMVar gate) | n <- [1..4::Int]]
          start k = atomicModifyIORef' launched (\keys -> (k:keys,()))
      withAsync (runExclusive 2 jobs start (\_ _ -> return ())) $ \batch -> do
        mapM_ (const (takeMVar ready)) [1,2::Int]
        cancel batch
        waitCatch batch >>= assertBool "lost cancellation" . isLeft
        readIORef launched >>= assertEqual "queued job started" 2 . length
      runExclusive 1 [('a', Just (), Set.singleton (), return 'x')] (const (return ())) (\_ _ -> return ())
        >>= (@?= [('a',Right 'x')])
  ]

bindingTests :: TestTree
bindingTests = testGroup "selected Git owner" $
  [ testCase ("gitfile redirected during " ++ name ++ if same then " within group" else " across groups") $
      withSandbox (redirect point same)
  | (point,name) <- [(BeforeLookup,"discovery wait"),(AfterLookup,"group wait"),(DuringLookup,"slow query")]
  , same <- [True,False] ] ++
  [ testCase "a malformed or incomplete common directory never authorizes Fetch" $ withSandbox $ \box -> do
      repo <- newRepo box "one"
      advanceRemote box repo "new\n"
      installGitWrapper box
        [ "if [ \"$2\" = --git-common-dir ]; then"
        , "  : > \"$root/queried\"; printf '.git'; exit 0; fi" ]
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        act t "f"
        settled t ["Fetch | err","incomplete"]
        doesFileExist (sandboxRoot box </> "queried") >>= (@?= True)
        calls <- recordedCalls box
        [() | Call _ ["fetch"] <- calls] @?= []
  , testCase "another repository in Git's own answer never authorizes Fetch" $ withSandbox $ \box -> do
      -- Nothing has changed on disk. Only Git says that it works somewhere else.
      repo <- newRepo box "one"
      other <- newRepo box "two"
      advanceRemote box repo "new\n"
      installGitWrapper box
        [ "if [ \"$2\" = --git-common-dir ] && [ \"${PWD##*/}\" = one ]; then"
        , "  : > \"$root/queried\"; echo '" ++ repoPath other ++ "/.git'; exit 0; fi" ]
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        act t "f"
        settled t ["one | Fetch | err","changed or Git found a different directory"]
        doesFileExist (sandboxRoot box </> "queried") >>= (@?= True)
        calls <- recordedCalls box
        [p | Call p ["fetch"] <- calls] @?= [repoPath other]
  , testCase "the gitfile is compared once more after the last answer" $ withSandbox lastLook
  , testCase "a store that comes in while a job waits is not written without a reservation" $ withSandbox newMember
  , testCase "changing the gitfile during an unfiltered preview stays refused through restoration" $
      withSandbox previewSwap
  ] ++
  [testCase ("ownership changes " ++ show phase) (withSandbox (changeDuring phase))
    | phase <- [AfterAdd,DuringReview,AfterCommit,BeforeCleanup]] ++
  [testCase ("Switch and a submodule: recursion " ++ name) (withSandbox (recursion setting))
    | (setting,name) <- [(Off,"off leaves it alone"),(On,"on moves it"),(OnTooLate,"turned on after Git's answer is refused")]]

data Recursion = Off | On | OnTooLate deriving Eq

-- Whether another store has to be reserved depends on a setting. Git reads it again when it switches.
recursion :: Recursion -> Sandbox -> Assertion
recursion setting box = do
  repo <- newRepo box "top"
  let path = repoPath repo
      sub = path </> "sub"
      root = sandboxRoot box
      git place = fixtureGit box place
      included = path </> ".git/more"
      option value = "[submodule]\n\trecurse = " ++ value ++ "\n"
  withSubmodule box path
  void $ git path ["branch","old"]
  moveSubmodule box path
  commitAll box path "newer submodule"
  void $ git path ["config","include.path","more"]
  writeFile included (option (if setting == On then "true" else "false"))
  writeFile (root </> "later") (option "true")
  before <- git sub ["rev-parse","HEAD"]
  older <- git path ["rev-parse","old:sub"]
  -- The first answer plans the batch and is checked again. The second is the last one before the switch.
  when (setting == OnTooLate) $ installGitWrapper box
    [ "if [ \"$1 $4\" = 'config submodule.recurse' ] && [ -f \"$root/armed\" ] &&"
    , "   { [ -f \"$root/first\" ] || { : > \"$root/first\"; false; }; }; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  cp \"$root/later\" .git/more || exit 92; : > \"$root/made\"; exit 0; fi" ]
  withProductOn box [] path ["--no-startup-refresh"] $ \t -> do
    menu t
    send t "a" >> waitFor t "(S)witch" >> waitKeyRead t
    send t "s" >> waitFor t "Branch:" >> waitLineRead t
    writeFile (root </> "armed") ""
    send t "old\r" >> menu t
    calls <- recordedCalls box
    moved <- git sub ["rev-parse","HEAD"]
    branch <- git path ["symbolic-ref","--short","HEAD"]
    assertBool "the two branches name the same submodule commit" (older /= before)
    if setting == OnTooLate then do
      doesFileExist (root </> "made") >>= (@?= True)
      [() | Call _ ("switch":_) <- calls] @?= []
      (branch,moved) @?= ("main",before)
      settled t ["| Switch | err","settings changed"]
    else (branch,moved) @?= ("old",if setting == On then older else before)

data Wait = BeforeLookup | AfterLookup | DuringLookup deriving Eq

-- A barrier around a real Git query distinguishes an initial snapshot
-- taken before the discovery queue from a check only after admission.
redirect :: Wait -> Bool -> Sandbox -> Assertion
redirect point same box = do
  first <- newRepo box "a"
  other <- newRepo box "outside"
  let second = scanRoot box </> "b"
      donor = sandboxRoot box </> "donor"
      root = sandboxRoot box
      source = if same then first else other
      git path = void . fixtureGit box path
      release = writeFile (root </> "go") ""
      held = case point of
        BeforeLookup -> "a:rev-parse:--git-common-dir"
        AfterLookup -> "a:fetch:"
        DuringLookup -> "b:rev-parse:--git-common-dir"
  git (repoPath first) ["worktree","add","-qb","side",second,"origin/main"]
  git (repoPath source) ["worktree","add","-qb","donor",donor,"origin/main"]
  original <- B.readFile (second </> ".git")
  change <- B.readFile (donor </> ".git")
  installGitWrapper box
    [ "if [ \"${PWD##*/}:$1:$2\" = '" ++ held ++ "' ] && [ ! -f \"$root/go\" ]; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  : > \"$root/held\""
    , "  n=0; while [ ! -f \"$root/go\" ]; do n=$((n+1)); [ $n -lt 1000 ] || exit 98; sleep .02; done"
    , "  : > \"$root/released\"; exit 0; fi" ]
  withProduct box ["--jobs","1","--no-startup-refresh"] $ \t -> do
    menu t
    send t "a" >> waitFor t "(F)etch" >> waitKeyRead t >> send t "f"
    flip finally release $ do
      eventually "owner barrier" $ do
        quietFor t 3
        here <- doesFileExist (root </> "held")
        return (if here then Just () else Nothing)
      B.writeFile (second </> ".git") change
    menu t
    doesFileExist (root </> "released") >>= (@?= True)
    calls <- recordedCalls box
    [() | Call p ["fetch"] <- calls, p == second] @?= []
    [() | Call p ["fetch"] <- calls, p == repoPath first] @?= [()]
    settled t ["b | Fetch | err","changed"]
    B.writeFile (second </> ".git") original
    forgetCalls box
    act t "f"
    afterCalls <- recordedCalls box
    [() | Call p ["fetch"] <- afterCalls, p == second] @?= [()]

-- Switch asks for one setting after Git has confirmed the owner, and then acts. Only the comparison of the directory
-- itself is left to notice a change during that question.
lastLook :: Sandbox -> Assertion
lastLook box = do
  (repo,path,donor) <- linked box
  let root = sandboxRoot box
      git place = fixtureGit box place
  void $ git (repoPath repo) ["branch","target"]
  void $ git path ["checkout","-q","--","a"]
  installGitWrapper box
    [ "if [ \"$1 $4\" = 'config submodule.recurse' ] && [ -f \"$root/armed\" ] &&"
    , "   { [ -f \"$root/first\" ] || { : > \"$root/first\"; false; }; }; then"
    , "  \"$root/bin/git-recorder\" \"$@\"; status=$?"
    , "  cat \"$root/donor/.git\" > .git; : > \"$root/made\"; exit $status; fi" ]
  before <- git donor ["symbolic-ref","HEAD"]
  withProductOn box [] path ["--no-startup-refresh"] $ \t -> do
    menu t
    send t "a" >> waitFor t "(S)witch" >> waitKeyRead t
    send t "s" >> waitFor t "Branch:" >> waitLineRead t
    writeFile (root </> "armed") ""
    send t "target\r" >> menu t
    doesFileExist (root </> "made") >>= (@?= True)
    calls <- recordedCalls box
    [() | Call _ ("switch":_) <- calls] @?= []
    git donor ["symbolic-ref","HEAD"] >>= (@?= before)
    settled t ["| Switch | err","changed"]

-- The plan for the batch was made before the first job began. In the meantime another module store has appeared.
newMember :: Sandbox -> Assertion
newMember box = do
  first <- newRepo box "a"
  parent <- newRepo box "p"
  let root = sandboxRoot box
      release = writeFile (root </> "go") ""
      fetches calls = [p | Call p ["fetch"] <- calls]
  installGitWrapper box
    [ "if [ \"${PWD##*/}:$1\" = a:fetch ]; then"
    , "  : > \"$root/held\""
    , "  n=0; while [ ! -f \"$root/go\" ]; do n=$((n+1)); [ $n -lt 1000 ] || exit 98; sleep .02; done; fi" ]
  withProduct box ["--jobs","1","--no-startup-refresh"] $ \t -> do
    menu t
    send t "a" >> waitFor t "(F)etch" >> waitKeyRead t >> send t "f"
    flip finally release $ do
      eventually "the first job" $ do
        quietFor t 3
        here <- doesFileExist (root </> "held")
        return (if here then Just () else Nothing)
      void $ fixtureGit box root ["init","-q","--bare",repoPath parent </> ".git/modules/late"]
    menu t
    calls <- recordedCalls box
    fetches calls @?= [repoPath first]
    settled t ["p | Fetch | err","can change have changed"]
    forgetCalls box
    act t "f"
    again <- recordedCalls box
    Set.fromList (fetches again) @?= Set.fromList [repoPath first,repoPath parent]

linked :: Sandbox -> IO (Repo,FilePath,FilePath)
linked box = do
  source <- newRepo box "primary"
  let path = scanRoot box </> "linked"
      donor = sandboxRoot box </> "donor"
  forM_ [("topic",path),("other",donor)] $ \(branch,work) ->
    void $ fixtureGit box (repoPath source) ["worktree","add","-qb",branch,"--track",work,"origin/main"]
  void $ fixtureGit box path ["config","push.default","upstream"]
  write path "a" "edit\n"
  return (source,path,donor)

previewSwap :: Sandbox -> Assertion
previewSwap box = do
  (_,path,donor) <- linked box
  old <- B.readFile (path </> ".git")
  withProductOn box [] path ["--no-startup-refresh"] $ \t -> do
    menu t
    preview <- ask t "one"
    assertBool (show preview) (any ("y = yes" `B.isInfixOf`) preview)
    copyFile (donor </> ".git") (path </> ".git")
    let again = do
          send t "u"
          waitFor t "Nothing to publish."
          when (os == "linux") (waitAnswered t)
          waitKeyRead t
          shown <- screen t
          assertBool (C.unpack shown) ("changed" `B.isInfixOf` shown)
    again
    B.writeFile (path </> ".git") old
    again
    send t "n" >> menu t
    fresh <- ask t "two"
    assertBool "fresh plan not recovered" (any ("y = yes" `B.isInfixOf`) fresh)
    send t "n" >> menu t

data Phase = AfterAdd | DuringReview | AfterCommit | BeforeCleanup deriving (Eq,Show)

changeDuring :: Phase -> Sandbox -> Assertion
changeDuring phase box = do
  (repo,path,donor) <- linked box
  let root = sandboxRoot box
      checkpoint = case phase of
        AfterAdd -> "[ \"$1 $2\" = 'update-index --add' ]"
        DuringReview -> "[ \"$1 $2\" = '--no-optional-locks status' ]"
        AfterCommit -> "[ \"$1\" = commit ]"
        BeforeCleanup -> "[ \"$4\" = 'HEAD^{commit}' ] && [ -f \"$root/rejected\" ]"
  write path "new" "added\n"
  old <- B.readFile (path </> ".git")
  before <- fixtureGit box path ["rev-parse","HEAD"]
  remote <- fixtureGit box (repoRemote repo) ["show-ref"]
  let donorState = mapM (fixtureGit box donor) [["rev-parse","HEAD"],["ls-files","--stage"],["status","--porcelain"]]
  donorBefore <- donorState
  when (phase == BeforeCleanup) $ writeHook (repoPath repo </> ".git") "pre-commit"
    ["touch \"$HOME/../rejected\"", "exit 1"]
  installGitWrapper box
    [ "if [ -f \"$root/changed\" ]; then"
    , "  case $1 in update-index|commit|push)"
    , "    printf '%s\\0' \"$PWD\" \"$@\" > \"$root/calls/$$\"; exit 99;; esac; fi"
    , "if [ -f \"$root/armed\" ] && " ++ checkpoint ++ "; then"
    , "  \"$root/bin/git-recorder\" \"$@\" || exit $?"
    , "  cat \"$root/donor/.git\" > .git; : > \"$root/changed\"; exit 0; fi" ]
  withProductOn box [] path ["--no-startup-refresh"] $ \t -> do
    menu t
    preview <- ask t "edit"
    assertBool (show preview) (any ("y = yes" `B.isInfixOf`) preview)
    send t "u"
    waitFor t "untracked files included? y = yes"
    when (os == "linux") (waitAnswered t)
    waitKeyRead t
    forgetCalls box
    writeFile (root </> "armed") ""
    send t "y" >> menu t
    doesFileExist (root </> "changed") >>= (@?= True)
    calls <- recordedCalls box
    let writes = [op | Call _ (op:_) <- calls, op `elem` ["commit","push","update-index"]]
    length (filter (== "update-index") writes) @?= if phase == DuringReview then 0 else 1
    length (filter (== "commit") writes) @?= if phase `elem` [BeforeCleanup,AfterCommit] then 1 else 0
    assertBool "push was attempted" ("push" `notElem` writes)
    settled t ["Commit & Push | err"]
    when (phase `elem` [AfterAdd,BeforeCleanup]) $
      readDetails t ["may still be staged: new"]
    B.writeFile (path </> ".git") old
    now <- fixtureGit box path ["rev-parse","HEAD"]
    (now /= before) @?= (phase == AfterCommit)
    fixtureGit box (repoRemote repo) ["show-ref"] >>= (@?= remote)
    donorState >>= (@?= donorBefore)
    staged <- fixtureGit box path ["diff","--cached","--name-only"]
    ("new" `elem` C.lines staged) @?= (phase `elem` [AfterAdd,BeforeCleanup])
