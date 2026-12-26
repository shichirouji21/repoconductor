{-# LANGUAGE OverloadedStrings #-}

-- | Git's real credential reader between a Fetch and a local upload-pack.
-- No transport can leave the sandbox. Helper replies go only to Git.
module AuthTests (authTests) where

import Control.Exception (finally)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import Sandbox
import System.Directory (doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

authTests :: TestTree
authTests = testGroup "Git credentials" $
  [ testCase ("missing " ++ unwords [if linked then "linked" else "independent",
                                     if single then "serial" else "default", if debug then "debug" else "normal"])
      (pair linked single debug Missing Missing)
  | linked <- [False, True], single <- [False, True], debug <- [False, True] ] ++
  [ testCase "explicit prompt off preserves a helper and an agent" (pair False False True Helper Agent)
  , testCase "a working helper does not supply the other repository" (pair False False False Helper Missing)
  , testCase "an available SSH askpass program is neither used nor in the way" available
  , testCase "explicit prompting is refused before transport" refused
  , testCase "URL secrets never reach either stream's retained edges or middle" cuts
  ]

-- Give the product an extra open terminal descriptor deliberately. Check
-- that the shell actually has all three routes before testing isolation.
dashboard :: Sandbox -> [(String,String)] -> [String] -> (Terminal -> IO ()) -> Assertion
dashboard box extra args check = do
  program <- productExecutable
  let environment = ("AUTH_ROOT", sandboxRoot box) : extra ++ productEnvironment box
      launch = unlines
        [ "stty rows 54 cols 160 || exit 91"
        , "exec 9<&0"
        , "[ -t 0 ] && [ -t 9 ] && ( : </dev/tty ) || exit 92"
        , "saved=$(stty -g) || exit 93", "\"$@\" || exit $?"
        -- Darwin sets PENDIN when restoring ICANON. Compare the full
        -- state after the first real line read has processed that flag.
        , "echo returned-to-shell"
        , "IFS= read -r line && [ \"$line\" = restored ] || exit 95"
        , "[ \"$(stty -g)\" = \"$saved\" ] || exit 94" ]
  requireSafeRepositories box environment (scanRoot box)
  onTerminal environment (sandboxRoot box) "/bin/sh"
    (["-c",launch,"sh",program,"--path",scanRoot box,"--no-startup-refresh"] ++ args) $ \t -> do
      menu t
      check t
      send t "q"
      waitFor t "returned-to-shell"
      waitLineRead t
      send t "restored\r"
      waitExit t >>= (@?= ExitSuccess)
      raw <- transcript t
      forM_ ["BUSY-WITNESS","PRIVATE-ASK","PRIVATE-CMD","PRIVATE-REPLY","\nPassword for ","\nUsername for "] $ \marker ->
        assertBool "a prompt or private value reached the terminal" (not (marker `B.isInfixOf` raw))
      untouched box

untouched :: Sandbox -> Assertion
untouched box = forM_ ["unsafe","asked","busy"] $ \file ->
  doesFileExist (sandboxRoot box </> file) >>= assertEqual file False

data Route = Missing | Helper | Agent deriving Eq

configure :: Sandbox -> Repo -> String -> String -> IO ()
configure box repo key value = void (fixtureGit box (repoPath repo) ["config", key, value])

-- The wrapper and transport make separate checks. Only the former expects
-- EOF on stdin. The latter must not read its Git protocol stream.
install :: Sandbox -> IO ()
install box = do
  let tool name = writeProgram (sandboxRoot box </> "bin" </> name)
      recorder =
        [ "event() { printf '%s %s %s\\n' \"$AUTH_ROW\" \"$1\" \"$$\" >> \"$AUTH_ROOT/events\"; }"
        , "unsafe() { echo \"$1\" >> \"$AUTH_ROOT/unsafe\"; exit 95; }"
        , "if [ -t 0 ] || [ -t 9 ] || ( : </dev/tty ) 2>/dev/null; then unsafe terminal; fi" ]
  writeFile (sandboxRoot box </> "events") ""
  installGitWrapper box $ recorder ++
    [ "if IFS= read -r input || [ -n \"${input-}\" ]; then unsafe input; fi"
    , "if [ \"$1\" = fetch ]; then"
    , "  export AUTH_ROW=${PWD##*/}"
    , "  event fetch"
    , "  \"$root/bin/git-recorder\" \"$@\"; status=$?"
    , "  event exit-$status; exit \"$status\""
    , "fi" ]
  tool "PRIVATE-ASK" ["#!/bin/sh", ": > \"$AUTH_ROOT/asked\"","exit 96"]
  tool "rc-upload" $ ["#!/bin/sh", "set -eu"] ++ recorder ++
    -- Empty and missing are different here: without GIT_ASKPASS Git goes on to the next program.
    [ "test \"${GIT_TERMINAL_PROMPT-}\" = 0 && test \"${GIT_ASKPASS-missing}\" = '' && test \"${SSH_ASKPASS-missing}\" = '' &&"
    , "  test \"${SSH_ASKPASS_REQUIRE-}\" = never && test \"${GCM_INTERACTIVE-}\" = never || unsafe environment"
    , "event transport"
    , "\"$AUTH_ROOT/bin/hold-manual\""
    , "if [ \"$AUTH_ROW\" = \"${AGENT_ROW-}\" ]; then"
    , "  test \"$GIT_SSH_COMMAND\" = 'rc-agent -oBatchMode=yes' || unsafe override"
    , "  rc-agent -oBatchMode=yes"
    , "else"
    , "  event fill; code=0"
    , "  printf 'protocol=https\\nhost=%s.invalid\\nusername=fixture\\n\\n' \"$AUTH_ROW\" |"
    , "    \"$AUTH_ROOT/bin/real-git\" credential fill >/dev/null || code=$?"
    , "  event result-$code; [ \"$code\" = 0 ] || exit 78"
    , "fi"
    , "event serve"
    , "exec \"$AUTH_ROOT/bin/real-git\" upload-pack \"$@\"" ]
  tool "rc-helper" $ ["#!/bin/sh", "set -eu"] ++ recorder ++
    [ "test \"$1\" = get && test \"$AUTH_ROW\" = alpha || unsafe routing"
    , "grep -Fx 'host=alpha.invalid' >/dev/null || unsafe request"
    , "event provided"
    , "printf 'username=fixture\\npassword=PRIVATE-REPLY\\n\\n'" ]
  tool "rc-agent" $ ["#!/bin/sh", "set -eu"] ++ recorder ++
    [ "test \"$AUTH_ROW\" = beta && test \"$1\" = -oBatchMode=yes &&"
    , "  test \"$SSH_AUTH_SOCK\" = \"$AUTH_ROOT/standin\" || unsafe agent"
    , "event agent" ]

events :: Sandbox -> IO [(ByteString,ByteString)]
events box = do
  records <- C.lines <$> B.readFile (sandboxRoot box </> "events")
  mapM decode records
  where
    decode entry = case C.words entry of
      [row, step, pid] | Just (n,"") <- C.readInt pid, n > 0 -> return (row,step)
      _ -> assertFailure "incomplete process record"

pair :: Bool -> Bool -> Bool -> Route -> Route -> Assertion
pair linked single debug left right = withSandbox $ \box -> do
  a <- newRepo box "alpha"
  b <- if not linked then newRepo box "beta" else do
    let path = scanRoot box </> "beta"
    void (fixtureGit box (repoPath a) ["worktree","add","-qb","side",path,"origin/main"])
    return (Repo path (repoRemote a))
  install box
  let entries = [("alpha",a,left), ("beta",b,right)]
      overlap = not (single || linked)
      args = ["--debug" | debug] ++ (if single then ["--jobs","1"] else [])
      -- The program is there in every case, and only sometimes forbidden.
      extra = ("SSH_ASKPASS","PRIVATE-ASK") : if left /= Helper then [] else
        [("GIT_TERMINAL_PROMPT","off"),("GIT_ASKPASS","")] ++ [("SSH_ASKPASS_REQUIRE","never") | right == Agent]
      agent = if right /= Agent then [] else
        [("AGENT_ROW","beta"),("SSH_AUTH_SOCK",sandboxRoot box </> "standin"),("GIT_SSH_COMMAND","rc-agent -oBatchMode=yes")]
      ref repo = fixtureGit box (repoPath repo) ["rev-parse","origin/main"]
      headOf repo = fixtureGit box (repoPath repo) ["rev-parse","HEAD"]
      expected :: Route -> [ByteString]
      expected Missing = ["fetch","transport","fill","result-128","exit-128"]
      expected Helper = ["fetch","transport","fill","provided","result-0","serve","exit-0"]
      expected Agent = ["fetch","transport","agent","serve","exit-0"]
  forM_ (if linked then [a] else [a,b]) $ \repo -> do
    advanceRemote box repo "new on remote\n"
    configure box repo "remote.origin.uploadpack" "rc-upload"
  when (left == Helper) $ do
    configure box a "credential.helper" "!rc-helper"
    configure box a "core.askPass" "PRIVATE-ASK"
  old <- headOf a
  forM_ [a,b] $ \repo -> ref repo >>= (@?= old)
  dashboard box (extra ++ agent) args $ \t -> do
    holdCommand box "manual"
    flip finally (releaseCommand box "manual" >> menu t) $ do
      send t "a" >> waitFor t "(C)ommit & Push" >> waitKeyRead t
      send t "f"
      eventually "live credential jobs" $ do
        quietFor t 5
        untouched box
        frame <- screen t
        let rows = map C.words (C.lines frame)
            marked name mark = any (\row -> take 1 row == [name] && mark `elem` row) rows
        when ("(Q)uit" `B.isInfixOf` frame && not ("(C)ommit & Push" `B.isInfixOf` frame))
          (assertFailure ("Fetch settled before the transport hold\n" ++ C.unpack frame))
        return (if marked "alpha" "run" && marked "beta" (if overlap then "run" else "wait") then Just () else Nothing)
      -- An unsafe environment ends the transport before it is held. Say that, and do not wait for the hold.
      eventually "the transports" $ do
        quietFor t 5
        untouched box
        begun <- length . filter ((== "transport") . snd) <$> events box
        return (if begun == (if overlap then 2 else 1) then Just () else Nothing)
      void (waitHeld box "manual" (if overlap then 2 else 1))
      echoing t >>= (@?= False)
      before <- events box
      sort [row | (row,"transport") <- before] @?= if overlap then ["alpha","beta"] else ["alpha"]
      send t "amprintf BUSY-WITNESS > \"$AUTH_ROOT/busy\"\r"
      echoing t >>= (@?= False)
      stillHeld box "manual"
    endedByRelease box "manual"
    logLines <- events box
    unless overlap $ map fst logLines @?= replicate (length (expected left)) "alpha" ++ replicate (length (expected right)) "beta"
    refreshes box >>= (@?= sort [repoPath a,repoPath b])
    forM_ entries $ \(name,repo,route) -> do
      [step | (row,step) <- logLines, row == name] @?= expected route
      headOf repo >>= (@?= old)
      new <- fixtureGit box (repoRemote repo) ["rev-parse","main"]
      assertBool "the origin has new work" (new /= old)
      ref repo >>= (@?= (if route == Missing then old else new))
      row <- rowOf t name
      ("err" `elem` row) @?= (route == Missing)
      when (route == Missing) (settled t [name <> " | Fetch | err","terminal prompts disabled","credential helper"])
    when (right == Missing) $ do
      readDetails t ["terminal prompts disabled", "credential helper", "SSH agent", "beta.invalid", "Exited with status 128"]
      send t "d" >> menu t
    promptBy t [("a","(M)anual"),("m","Command:")]
    echoing t >>= (@?= True)
    send t "printf fresh > \"$AUTH_ROOT/fresh-${PWD##*/}\"\r" >> menu t
    forM_ ["alpha","beta"] $ \name -> B.readFile (sandboxRoot box </> ("fresh-" ++ name)) >>= (@?= "fresh")

available :: Assertion
available = withSandbox $ \box -> do
  repo <- newRepo box "solo"
  tool <- return (sandboxRoot box </> "bin" </> "PRIVATE-ASK")
  writeProgram tool ["#!/bin/sh", ": > \"$AUTH_ROOT/asked\"","exit 96"]
  advanceRemote box repo "new on remote\n"
  dashboard box [("SSH_ASKPASS",tool)] [] $ \t -> do
    act t "f"
    rowOf t "solo" >>= assertBool "a Fetch without authentication failed" . notElem "err"
    new <- fixtureGit box (repoRemote repo) ["rev-parse","main"]
    fixtureGit box (repoPath repo) ["rev-parse","origin/main"] >>= (@?= new)
    old <- fixtureGit box (repoPath repo) ["rev-parse","HEAD"]
    assertBool "the origin has new work" (new /= old)

refused :: Assertion
refused = withSandbox $ \box -> do
  repo <- newRepo box "solo"
  advanceRemote box repo "pending\n"
  install box
  configure box repo "remote.origin.uploadpack" "rc-upload"
  let ref = fixtureGit box (repoPath repo) ["rev-parse","origin/main"]
      blocked extra key = do
        forgetCalls box
        dashboard box extra ["--debug"] $ \t -> do
          act t "f"
          settled t ["solo | Fetch | err",key <> " requests interactive input","credential helper"]
          calls <- recordedCalls box
          assertBool "policy was never queried" (any ((== ["config","--null","--get-regexp"]) . take 3 . callArguments) calls)
          [args | Call _ args@("fetch":_) <- calls] @?= []
          events box >>= (@?= [])
  before <- ref
  forM_ [("GIT_TERMINAL_PROMPT","1","GIT_TERMINAL_PROMPT"),("GIT_ASKPASS","PRIVATE-ASK","Git askpass"),
         ("SSH_ASKPASS_REQUIRE","prefer","SSH askpass"),("SSH_ASKPASS_REQUIRE","force","SSH askpass"),
         ("GIT_SSH_COMMAND","PRIVATE-CMD -o BatchMode=no","The SSH command"),
         ("GCM_INTERACTIVE","always","The credential helper configuration")] $ \(key,value,label) ->
    blocked [(key,value)] label
  configure box repo "core.askPass" "PRIVATE-ASK"
  blocked [] "Git askpass"
  configure box repo "core.sshCommand" "PRIVATE-CMD -tt"
  blocked [("GIT_ASKPASS","")] "The SSH command"
  ref >>= (@?= before)

cuts :: Assertion
cuts = forM_ [False,True] $ \debug -> withSandbox $ \box -> do
  void (newRepo box "masked")
  let padding n = B.take n (B.concat (replicate (n `div` 121 + 1) (B.replicate 120 120 <> "\n")))
      payload channel =
        let headLine = "head-" <> channel <> "\n"
            prefix = "\nurl=https://"
            tailLine = "\ntail-" <> channel <> "\n"
        in headLine <> padding (4096 - B.length headLine - B.length prefix - 8)
           <> prefix <> "USER-" <> channel <> "-HIDDEN@host/path\n" <> padding 18000
           <> "\nfatal: middle-" <> channel <> " (https://owner:PASS-" <> channel <> "@host/path?token=MIDDLE-" <> channel <> ")\n"
           <> "url=https://host/path?value=QUERY-" <> channel <> "-PRIVATE"
           <> tailLine <> padding (8192 - 8 - B.length tailLine)
  forM_ ["OUT","ERR"] $ \channel ->
    B.writeFile (sandboxRoot box </> C.unpack channel) (payload channel)
  installGitWrapper box
    [ "if [ \"$1\" = fetch ]; then"
    , "  cat \"$root/OUT\"; cat \"$root/ERR\" >&2; exit 78; fi" ]
  dashboard box [] ["--debug" | debug] $ \t -> do
    act t "f"
    settled t ["masked | Fetch | err","middle-"]
    readDetails t ["stdout | head-OUT","stderr | head-ERR","stdout | fatal: middle-OUT","stderr | fatal: middle-ERR",
                   "stdout | tail-OUT","stderr | tail-ERR","output truncated","Exited with status 78"]
    raw <- transcript t
    forM_ ["USER-","-HIDDEN","PASS-","MIDDLE-","QUERY-","-PRIVATE"] $ \marker ->
      assertBool "a diagnostic canary survived a retention cut" (not (marker `B.isInfixOf` raw))
    send t "d" >> menu t
