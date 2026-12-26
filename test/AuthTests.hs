{-# LANGUAGE OverloadedStrings #-}

-- | Git's real credential reader between a Fetch and a local upload-pack.
-- No transport can leave the sandbox. Helper replies go only to Git.
module AuthTests (authTests, dashboard) where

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
  , testCase "a trace needs a target: what only shapes one does not stop a Fetch" traces
  , testCase "no built-in Git is told the name of the terminal, and Manual still is" unnamed
  ] ++
  [ testCase ("a signing program that looks for the terminal by name finds none, and " ++ end) (signing arm)
  | (arm, end) <- [(Fails,"its failure is reported"), (Signs,"a signed commit is published"), (Off,"is not started when signing is off")] ]

-- Give the product an extra open terminal descriptor deliberately. Check
-- that the shell actually has all three routes before testing isolation.
dashboard :: Sandbox -> [(String,String)] -> [String] -> (Terminal -> IO ()) -> Assertion
dashboard box extra args check = do
  program <- productExecutable
  let environment = ("AUTH_ROOT", sandboxRoot box) : extra ++ productEnvironment box
      launch = unlines
        [ "stty rows 54 cols 160 || exit 91"
        , "if [ -f \"$AUTH_ROOT/setup\" ]; then . \"$AUTH_ROOT/setup\" || exit 90; fi"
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

-- What the shell sets here is not seen by the fixtures' own Git, so nothing is ever traced.
traces :: Assertion
traces = withSandbox $ \box -> do
  repo <- newRepo box "solo"
  installGitWrapper box []
  let ref = fixtureGit box (repoPath repo) ["rev-parse","origin/main"]
      sink = sandboxRoot box </> "sink"
      fetching variables check = do
        forgetCalls box
        writeFile (sandboxRoot box </> "setup") (unlines ["export " ++ name ++ "='" ++ value ++ "'" | (name,value) <- variables])
        dashboard box [] ["--debug"] $ \t -> do
          act t "f"
          calls <- recordedCalls box
          check t (length [() | Call _ ("fetch":_) <- calls])
        doesFileExist sink >>= assertEqual "something was traced" False
      goes variables = do
        advanceRemote box repo (C.pack (show (length variables) ++ " more\n"))
        fetching variables $ \t fetches -> do
          rowOf t "solo" >>= assertBool (show variables) . notElem "err"
          fetches @?= 1
        new <- fixtureGit box (repoRemote repo) ["rev-parse","main"]
        ref >>= (@?= new)
      stays variables = do
        before <- ref
        fetching variables $ \t fetches -> do
          fetches @?= 0
          settled t ["solo | Fetch | err","Not started","Git tracing"]
          raw <- transcript t
          assertBool "a trace target was shown" (not (C.pack sink `B.isInfixOf` raw))
        ref >>= (@?= before)
  goes [("GIT_TRACE2_BRIEF","1")]
  goes [("GIT_TRACE_REDACT","0"),("GIT_TRACE2_PERF_BRIEF","true"),("GIT_TRACE2_EVENT_NESTING","9"),("GIT_TRACE2_MAX_FILES","5"),("GIT_TRACE2_DST_DEBUG","1")]
  advanceRemote box repo "not to be fetched\n"
  stays [("GIT_TRACE2_BRIEF","1"),("GIT_TRACE2",sink)]
  -- Git takes a target from its settings unless the variable has a value.
  configure box repo "trace2.eventTarget" sink
  stays []
  stays [("GIT_TRACE2_EVENT","")]
  goes [("GIT_TRACE2_EVENT","0")]

-- | Lines for the shell that owns the terminal. It exports the name of the terminal as signing programs, remote logins
-- and private scripts expect it, and as one variable nobody has heard of.
nameTerminal :: [String]
nameTerminal =
  [ "tty > \"$AUTH_ROOT/terminal\" || exit 89", "name=$(cat \"$AUTH_ROOT/terminal\")", "case $name in /dev/*[0-9]) ;; *) exit 88 ;; esac"
  , "export GPG_TTY=\"$name\" SSH_TTY=\"$name\" TTY=\"$name\" UNKNOWN_SCREEN=\"$name\"" ]

-- | Shell code that says which variables of this process hold exactly the name of the terminal.
named :: String
named = "names=$(env | grep \"=$(cat \"$AUTH_ROOT/terminal\")\\$\" | sed 's/=.*//' | sort | tr '\\n' ' ')"

everyName :: ByteString
everyName = "GPG_TTY SSH_TTY TTY UNKNOWN_SCREEN "

unnamed :: Assertion
unnamed = withSandbox $ \box -> do
  repo <- newRepo box "solo"
  void (fixtureGit box (repoPath repo) ["branch","other"])
  advanceRemote box repo "new on remote\n"
  installGitWrapper box [named, "printf '%s: %s\\n' \"$1\" \"$names\" >> \"$root/named\""]
  -- The first call comes from the shell and shows that the wrapper would see the name.
  writeFile (sandboxRoot box </> "setup") (unlines (nameTerminal ++ ["git detector >/dev/null 2>&1 || :"]))
  dashboard box [] [] $ \t -> do
    act t "f" >> act t "p"
    write (repoPath repo) "a" "changed here\n"
    _ <- ask t "message"
    report <- confirmed t
    take 1 (map (B.take 10) (about "solo" report)) @?= ["committed "]
    promptBy t [("a","(S)witch"),("s","Branch:")]
    send t "other\r" >> menu t
    send t "u" >> menu t
    promptBy t [("a","(M)anual"),("m","Command:")]
    send t "printf '%s' \"$GPG_TTY\" > \"$AUTH_ROOT/manual\"\r" >> menu t
  seen <- C.lines <$> B.readFile (sandboxRoot box </> "named")
  take 1 seen @?= ["detector: " <> everyName]
  let calls = drop 1 seen
      command = C.takeWhile (/= ':')
  filter (not . (": " `B.isSuffixOf`)) calls @?= []
  forM_ ["rev-parse","config","fetch","pull","commit","push","switch","status"] $ \wanted ->
    assertBool ("not seen: " ++ C.unpack wanted) (wanted `elem` map command calls)
  terminal <- C.takeWhile (/= '\n') <$> B.readFile (sandboxRoot box </> "terminal")
  B.readFile (sandboxRoot box </> "manual") >>= (@?= terminal)

occurrences :: ByteString -> ByteString -> Int
occurrences part text = case B.breakSubstring part text of
  (_,"") -> 0
  (_,rest) -> 1 + occurrences part (B.drop (B.length part) rest)

data Signing = Fails | Signs | Off deriving Eq

-- | Git's real commit with a stand-in for the signing program. It has no key and asks nothing. If it knows the name of
-- the terminal it writes there, which a session of its own does not prevent. The shell that owns the terminal starts it
-- first, to show that this would be seen.
signing :: Signing -> Assertion
signing arm = withSandbox $ \box -> do
  repo <- newRepo box "solo"
  let program = sandboxRoot box </> "bin" </> "rc-sign"
      marker = "SIGNER-ON-TERMINAL"
      headOf path = fixtureGit box path ["rev-parse","main"]
  writeProgram program $
    [ "#!/bin/sh", named, "printf '%s: %s\\n' \"${SIGNER_OF-product}\" \"$names\" >> \"$AUTH_ROOT/signers\""
    , "if [ -n \"$names\" ]; then echo " ++ marker ++ " > \"$(cat \"$AUTH_ROOT/terminal\")\"; fi"
    , "if ( : </dev/tty ) 2>/dev/null; then echo terminal >> \"$AUTH_ROOT/unsafe\"; fi" ] ++
    (if arm == Fails then ["echo 'stand-in: signing failed, no way to ask' >&2", "exit 2"] else
      [ "cat > /dev/null", "printf '\\n[GNUPG:] SIG_CREATED \\n' >&2"
      , "printf '%s\\n' '-----BEGIN PGP SIGNATURE-----' '' stand-in '-----END PGP SIGNATURE-----'" ])
  writeFile (sandboxRoot box </> "setup") (unlines (nameTerminal ++ ["SIGNER_OF=shell rc-sign </dev/null >/dev/null 2>&1; rm -f \"$AUTH_ROOT/unsafe\""]))
  old <- headOf (repoPath repo)
  write (repoPath repo) "a" "two\n"
  configure box repo "gpg.program" program
  configure box repo "commit.gpgSign" (if arm == Off then "false" else "true")
  before <- snapshot box (repoPath repo)
  dashboard box [] [] $ \t -> do
    _ <- ask t "message"
    report <- confirmed t
    if arm == Fails
      then do
        assertBool (show report) (any ("commit not created" `B.isInfixOf`) (about "solo" report) &&
                                  any ("stand-in: signing failed, no way to ask" `B.isInfixOf`) (about "solo" report))
        snapshot box (repoPath repo) >>= assertUnchanged "the repository" before
      else take 1 (map (B.take 10) (about "solo" report)) @?= ["committed "]
    raw <- transcript t
    occurrences (C.pack marker) raw @?= 1
  new <- headOf (repoPath repo)
  headOf (repoRemote repo) >>= (@?= new)
  (new /= old) @?= (arm /= Fails)
  content <- fixtureGit box (repoPath repo) ["cat-file","commit","main"]
  ("gpgsig -----BEGIN PGP SIGNATURE-----" `B.isInfixOf` content) @?= (arm == Signs)
  signers <- C.lines <$> B.readFile (sandboxRoot box </> "signers")
  signers @?= ("shell: " <> everyName) : ["product: " | arm /= Off]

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
