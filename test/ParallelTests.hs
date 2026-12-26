{-# LANGUAGE OverloadedStrings #-}

module ParallelTests (parallelTests) where

import Control.Exception (catch, finally, throwIO, try)
import Control.Monad (foldM, forM_, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import qualified Data.Set as Set
import System.Directory (removeFile, removePathForcibly)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Fixtures (withSubmodule)
import Sandbox
import Terminal
import TerminalTests

data Trial = Fetch | LateFailure | Pull | Switch | Publish Bool | Recursive Bool deriving Eq

parallelTests :: TestTree
parallelTests = testGroup "parallel Git actions"
  [ testCase name (withSandbox (exercise trial))
  | (trial, name) <-
      [ (Fetch, "discovery and Fetch fill two slots without admitting a waiting sibling")
      , (LateFailure, "a real Fetch fails late and its sibling advances a different tracking ref")
      , (Pull, "two linked Pulls and two independent fast forwards")
      , (Switch, "after the first Switch Git refuses the same branch in its sibling")
      , (Publish False, "distinct upstreams publish while a sibling waits through commit and push")
      , (Publish True, "the first push advances the shared upstream and invalidates the sibling preview")
      , (Recursive False, "on-demand Fetch enters the child's store before its separately selected sibling")
      , (Recursive True, "configured recursive Fetch enters the child's store before its separately selected sibling")
      ] ]

-- A and S share a store. B has A's basename. C is initially over the cap.
-- Let B finish first. C must then enter with A still held and S waiting.
exercise :: Trial -> Sandbox -> Assertion
exercise trial box = do
  a <- newRepo box "a/twin"
  b <- newRepo box "c/twin"
  c <- newRepo box "d/later"
  let sibling = scanRoot box </> "b/sibling"
      paths = [repoPath a, sibling, repoPath b, repoPath c]
      probing = trial == Fetch
      tokens = ["A","B","C"] ++ ["q" ++ x | probing, x <- ["A","S","B","C"]]
      latch token = sandboxRoot box </> ("wait-" ++ token)
  (during, check) <- prepare box trial a sibling b c
  monitor box trial
  withProductWindow 45 150 box ["--no-startup-refresh","--jobs","2"] $ \terminal -> do
    menu terminal
    trigger <- case trial of
      Publish _ -> do
        preview <- ask terminal "linked"
        assertBool (show preview) ("Will be changed (4):" `elem` preview)
        return "y"
      Switch -> promptBy terminal [("a","(S)witch"),("s","Branch:")] >> return "topic\r"
      _ -> do
        send terminal "a" >> waitFor terminal "(F)etch" >> waitKeyRead terminal
        return (if trial == Pull then "p" else "f")
    forgetCalls box
    forM_ tokens $ \token -> writeFile (latch token) ""
    writeFile (sandboxRoot box </> "events") ""
    let release = removeFile . latch
        gates = do
          send terminal trigger
          when probing $ do
            held box terminal ["qA","qS"] ["qB","qC"] []
            release "qS"
            held box terminal ["qA","qB"] ["qC"] []
            release "qA"
            release "qB"
            held box terminal ["qC"] [] []
            release "qC"
          held box terminal ["A","B"] ["S","C"] [("[#1]","run"),("sibling","wait"),("[#3]","run"),("later","wait")]
          during
          release "B"
          held box terminal ["A","C"] ["S"] [("[#1]","run"),("sibling","wait"),("later","run")]
          release "C"
          release "A"
    -- If the ordering assertion fails, unblock every Git first and let
    -- the product settle its children before reporting that failure.
    result <- try (gates `finally` mapM_ (removePathForcibly . latch) tokens)
    menu terminal
    either (throwIO :: HUnitFailure -> IO ()) return result
    frameAtEnd <- screen terminal
    logLines <- events box
    audit trial logLines `catch` (\failure -> assertFailure (show (failure :: HUnitFailure) ++ "\n" ++ C.unpack frameAtEnd))
    refreshes box >>= (@?= sort paths)
    check
    frame <- screen terminal
    forM_ ["[#1]", "sibling", "[#3]", "later"] $ \name -> do
      row <- rowOf terminal name
      let failed = (trial == LateFailure && name == "[#1]") ||
            (trial `elem` [Switch, Publish True] && name == "sibling")
      assertBool (C.unpack frame) (if failed then "err" `elem` row else "err" `notElem` row && "warn" `notElem` row)
    case trial of
      LateFailure -> settled terminal ["Fetch | err", "late fetch failure"]
      Switch -> do
        settled terminal ["sibling | Switch | err", "topic"]
        details <- C.unlines <$> linesOfDetails terminal
        assertBool (C.unpack details) (any (`B.isInfixOf` details) ["worktree", "already checked out"])
      Publish True -> do
        settled terminal ["sibling | Commit & Push | err"]
        assertBool (C.unpack frame) (any (`B.isInfixOf` frame)
          ["Refused after the preview", "refused: changed since the preview"])
        readDetails terminal ["changed since the preview", "behind its upstream by 1 commit"]
      _ -> return ()
    send terminal "q"
    waitExit terminal >>= (@?= ExitSuccess)

-- The hook is inside a real reference update, fast forward or checkout.
-- Publication instead holds the successful HEAD readback between stages.
prepare :: Sandbox -> Trial -> Repo -> FilePath -> Repo -> Repo -> IO (Assertion, Assertion)
prepare box trial a sibling b c = do
  let first = repoPath a
      repos = [a,b,c]
      paths = first : sibling : map repoPath [b,c]
      git path = void . fixtureGit box path
      ref path name = fixtureGit box path ["rev-parse", name]
      link path = git path ["worktree","add","-q","--track","-b","side",sibling,"origin/main"]
      ahead repo = advanceRemote box repo "new upstream\n"
      current repo path name = ref (repoRemote repo) "main" >>= \want -> ref path name >>= (@?= want)
      hook path token = writeHook path "reference-transaction" $
        [ "[ \"$1\" = committed ] || exit 0"
        , "grep ' refs/remotes/origin/main$' >/dev/null || exit 0" ] ++ hold token
      hold token = ["root=\"$HOME/..\"", "token=" ++ token, ". \"$root/pause\""]
      independent = forM_ [(b,"B"),(c,"C")] $ \(repo,token) -> do
        ahead repo
        hook (repoPath repo </> ".git") token
      checkedOthers = forM_ [b,c] $ \repo -> current repo (repoPath repo) "origin/main"
  case trial of
    Recursive configured -> do
      withSubmodule box first
      git first ["push","-q"]
      let child = first </> "sub"
      remote <- C.unpack <$> fixtureGit box child ["remote","get-url","origin"]
      let library = Repo child remote
      link child
      when configured (git first ["config","fetch.recurseSubmodules","true"])
      seed <- newClone box a "superproject"
      let advance content = do
            advanceRemote box library content
            new <- ref remote "main"
            old <- ref child "origin/main"
            assertBool "no new submodule commit" (old /= new)
            git seed ["update-index","--add","--cacheinfo","160000",C.unpack new,"sub"]
            git seed ["commit","-q","-m","advance gitlink"]
            git seed ["push","-q","--recurse-submodules=no"]
            return new
      -- A native control must transfer the child's new ref. Give the
      -- TUI a second, genuinely missing commit to fetch on demand.
      before <- advance "native control\n"
      git first ["fetch","-q"]
      ref child "origin/main" >>= (@?= before)
      new <- advance "new recursive work\n"
      ref sibling "origin/main" >>= (@?= before)
      hook (first </> ".git/modules/sub") "A"
      independent
      let moved = ref sibling "origin/main" >>= (@?= new)
      return (moved, moved >> checkedOthers >> current a first "origin/main")
    Publish shared -> do
      link first
      git first ["config","push.default","upstream"]
      unless shared $ do
        git sibling ["push","-qu","origin","refs/heads/side:refs/heads/side"]
        fixtureGit box sibling ["rev-parse","--symbolic-full-name","@{upstream}"] >>= (@?= "refs/remotes/origin/side")
      forM_ paths $ \path -> write path "a" (C.pack path)
      before <- ref sibling "HEAD"
      index <- fixtureGit box sibling ["rev-parse","--absolute-git-dir"]
      let file = C.unpack index </> "index"
      saved <- B.readFile file
      let published path remote branch = do
            now <- ref path "HEAD"
            assertBool "no new commit" (now /= before)
            ref remote branch >>= (@?= now)
            fixtureGit box path ["show","HEAD:a"] >>= (@?= C.pack path)
          during = do
            now <- ref first "HEAD"
            assertBool "hold preceded the real commit" (now /= before)
            ref (repoRemote a) "main" >>= (@?= before)
          check = do
            forM_ repos $ \repo -> published (repoPath repo) (repoRemote repo) "main"
            if shared then do
              ref sibling "HEAD" >>= (@?= before)
              B.readFile file >>= (@?= saved)
            else published sibling (repoRemote a) "side"
      return (during, check)
    _ -> do
      link first
      case trial of
        Switch -> forM_ (zip repos ["A","B","C"]) $ \(repo,token) -> do
          git (repoPath repo) ["branch","topic"]
          writeHook (repoPath repo </> ".git") "post-checkout" (hold token)
        Pull -> forM_ (zip repos ["A","B","C"]) $ \(repo,token) -> do
          ahead repo
          writeHook (repoPath repo </> ".git") "post-merge" (hold token)
        _ -> do
          git first ["remote","add","another",repoRemote a]
          git first ["fetch","-q","another"]
          git sibling ["branch","--set-upstream-to=another/main"]
          ahead a
          hook (first </> ".git") "A"
          independent
      let branch path name = fixtureGit box path ["branch","--show-current"] >>= (@?= name)
          during = case trial of
            Switch -> branch first "topic"
            Pull -> current a first "HEAD"
            _ -> current a first "origin/main"
          check = case trial of
            Switch -> mapM_ (\repo -> branch (repoPath repo) "topic") repos >> branch sibling "side"
            Pull -> do
              forM_ repos $ \repo -> current repo (repoPath repo) "HEAD"
              current a sibling "HEAD"
              forM_ paths $ \path -> B.readFile (path </> "a") >>= (@?= "new upstream\n")
            _ -> current a first "origin/main" >> current a sibling "another/main" >> checkedOthers
      return (during, check)

-- One append per event. Record completion only after the actual Git that
-- supplies the effect has returned. All holds have an independent expiry.
monitor :: Sandbox -> Trial -> IO ()
monitor box trial = do
  writeFile (sandboxRoot box </> "pause") $ unlines
    [ "if [ -e \"$root/wait-$token\" ]; then"
    , "  printf 'hold %s\\n' \"$token\" >> \"$root/events\""
    , "  ticks=0"
    , "  while [ -e \"$root/wait-$token\" ]; do"
    , "    ticks=$((ticks + 1))"
    , "    if [ \"$ticks\" -ge 3000 ]; then printf 'expired %s\\n' \"$token\" >> \"$root/events\"; exit 97; fi"
    , "    sleep 0.02"
    , "  done"
    , "  printf 'release %s\\n' \"$token\" >> \"$root/events\""
    , "fi" ]
  installGitWrapper box $
    [ "[ -f \"$root/events\" ] || exec \"$root/bin/git-recorder\" \"$@\""
    , "case \"$PWD\" in"
    , "  */a/twin) id=A;; */b/sibling) id=S;; */c/twin) id=B;; */d/later) id=C;;"
    , "  *) exec \"$root/bin/git-recorder\" \"$@\";; esac"
    , "case \"$1\" in"
    , "  fetch|pull|switch|commit|push|update-index) op=$1;;"
    , "  --no-optional-locks) [ \"$2\" = status ] && op=review;;"
    , "  rev-parse)"
    , "    if [ \"$2\" = --git-common-dir ] && [ -e \"$root/wait-q$id\" ]; then op=probe; id=q$id; fi"
    , "    if [ \"$4\" = 'HEAD^{commit}' ] && [ -e \"$root/committed-$id\" ]; then op=readback; fi;;"
    , "esac"
    , "[ -n \"$op\" ] || exec \"$root/bin/git-recorder\" \"$@\""
    , "printf 'start %s %s\\n' \"$id\" \"$op\" >> \"$root/events\""
    , "\"$root/bin/git-recorder\" \"$@\"; result=$?"
    , "if [ \"$result\" = 0 ]; then"
    , "  case \"$op\" in"
    , "    commit) : > \"$root/committed-$id\";;"
    , "    probe|readback) token=$id; . \"$root/pause\";;"
    , "  esac" ] ++
    [ "  if [ \"$op-$id\" = fetch-A ]; then echo 'error: late fetch failure' >&2; result=71; fi" | trial == LateFailure ] ++
    [ "fi"
    , "printf 'end %s %s %s\\n' \"$id\" \"$op\" \"$result\" >> \"$root/events\""
    , "exit \"$result\"" ]

type Record = [B.ByteString]

events :: Sandbox -> IO [Record]
events box = map C.words . C.lines <$> B.readFile (sandboxRoot box </> "events")

held :: Sandbox -> Terminal -> [B.ByteString] -> [B.ByteString] -> [(B.ByteString,B.ByteString)] -> Assertion
held box terminal wanted waiting rows = eventually ("held " ++ show wanted) $ do
  quietFor terminal 2
  frame <- screen terminal
  logLines <- events box
  let says name state = any (\row -> take 1 row == [name] && state `elem` row) (map C.words (C.lines frame))
      present token = ["hold",token] `elem` logLines
      early = [name | ["start",name,_] <- logLines, name `elem` waiting]
      lost = [name | ["end",name,op,_] <- logLines, name `elem` wanted, op `notElem` ["review","commit"]]
  unless (null early && null lost) $
    assertFailure ("wrong admission or missing hold: " ++ show logLines ++ "\n" ++ C.unpack frame)
  return (if all present wanted && all (uncurry says) rows then Just () else Nothing)

-- Check every recorded interval and result, including the first common
-- directory queries. Two active jobs are required in each measured phase.
audit :: Trial -> [Record] -> Assertion
audit trial logLines = do
  let roles = ["A","S","B","C"]
      steps who = case trial of
        Publish shared | shared && who == "S" -> ["review"]
                       | otherwise -> ["review","commit","readback","push"]
        Switch -> ["switch"]
        Pull -> ["pull"]
        _ -> ["fetch"]
      probes = ["q" <> who | trial == Fetch, who <- roles]
      latches = ["A","B","C"] ++ probes
      starts who = [op | ["start",name,op] <- logLines, name == who]
      witness = show logLines
  forM_ roles $ \who -> assertEqual witness (steps who) (starts who)
  forM_ probes $ \who -> assertEqual witness ["probe"] (starts who)
  forM_ latches $ \token ->
    assertEqual witness ["hold","release"] [event | [event,name] <- logLines, name == token]
  let beforeSibling = takeWhile ((/= ["start","S"]) . take 2) logLines
  assertBool witness (["end","A",last (steps ("A" :: B.ByteString))] `elem` map (take 3) beforeSibling)
  (active,discovery,actions) <- foldM step (Set.empty,0,0) logLines
  assertBool witness (Set.null active && actions == 2 && discovery == (if trial == Fetch then 2 else 0))
  where
    step (active,discovery,actions) record = do
      let verify = assertBool (show logLines)
      case record of
        ["start",who,op] -> do
          let new = Set.insert (who,op) active
              count = Set.size new
              both = all (\name -> any ((== name) . fst) new) ["A","S"]
          verify (count == Set.size active + 1 && count <= 2 && not both)
          return (if op == "probe" then (new,max discovery count,actions) else (new,discovery,max actions count))
        ["end",who,op,code] -> do
          verify (Set.member (who,op) active)
          verify $ case (trial,who) of
            (LateFailure,"A") -> code == "71"
            (Switch,"S") -> code == "128"
            _ -> code == "0"
          return (Set.delete (who,op) active,discovery,actions)
        [event,_] | event `elem` ["hold","release"] -> return (active,discovery,actions)
        _ -> assertFailure ("bad or expired hold: " ++ show logLines)
