{-# LANGUAGE OverloadedStrings #-}

-- | Which Git runs, and what the user reads when there is none to run.
module GitStartTests (gitPathTests, gitStartTests) where

import Control.Monad (forM_, unless, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import System.Directory
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink, setFileMode)
import System.Process (CreateProcess(..), readCreateProcessWithExitCode)
import Publish.Git (contacting, environmentOf, forAction, git, openGitIn, succeeded)
import Publish.Model (ChangeKind(..))
import Fixtures (committed)
import Sandbox
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

-- | The environment that a Git from PATH gets. The terminal is not needed to see it.
gitPathTests :: TestTree
gitPathTests = testGroup "Git on PATH"
  [ testCase "inventory, default SSH and mixed recursion" $
      answering $ \sandbox open calls -> do
        how <- open [] >>= success
        active <- forAction how (scanRoot sandbox) >>= success
        environmentOf active "GIT_SSH" @?= Nothing
        result <- git active (scanRoot sandbox) ["probe"]
        assertBool "the default SSH command failed" (succeeded result)
        mixed <- contacting False [] active
        environmentOf mixed "GIT_SSH_COMMAND" @?= Nothing
        seen <- C.lines <$> B.readFile calls
        take 1 seen @?= ["rev-parse --local-env-vars"]
        drop 2 seen @?= ["probe", "ssh -oBatchMode=yes"]
  , testCase "honor explicit SSH commands, including empty settings" $
      answering $ \sandbox open _ ->
        forM_ [ ("GIT_SSH_COMMAND", ""), ("GIT_SSH_COMMAND", "/usr/bin/ssh"), ("GIT_SSH", ""), ("GIT_SSH", "custom")
              , ("GIT_SSH_VARIANT", "simple") ] $ \setting -> do
          how <- open [setting] >>= success
          active <- forAction how (scanRoot sandbox) >>= success
          mixed <- contacting False [] active
          forM_ [active, mixed] $ \chosen -> do
            environmentOf chosen (fst setting) @?= Just (snd setting)
            environmentOf chosen "GIT_SSH_COMMAND" @?= lookup "GIT_SSH_COMMAND" [setting]
  ]
  where
    success = either (assertFailure . C.unpack) return
    -- A stand-in that answers the questions before an action, and an ssh that says how it was called.
    answering use = withSandbox $ \sandbox -> do
      directory <- place sandbox "a user's 50% tools"
      let calls = sandboxRoot sandbox </> "invocations"
      writeProgram (directory </> "ssh") ["#!/bin/sh", "printf 'ssh %s\\n' \"$*\" >> \"$MARK\""]
      writeProgram (directory </> "git")
        [ "#!/bin/sh"
        , "printf '%s\\n' \"$*\" >> \"$MARK\""
        , "case \"$1\" in"
        , "  rev-parse) printf '%s\\n' GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE GIT_OBJECT_DIRECTORY GIT_COMMON_DIR;;"
        , "  config) exit 1;;"
        , "  probe) exec /bin/sh -c \"$GIT_SSH_COMMAND\";;"
        , "esac" ]
      let environment = ("MARK", calls) : withoutGit sandbox [directory]
      requireSafeRepositories sandbox environment (scanRoot sandbox)
      use sandbox (\more -> openGitIn (directory </> "git") (more ++ environment)) calls

gitStartTests :: TestTree
gitStartTests = testGroup "the user's Git"
  [ testCase "the first git on PATH runs, for status and for an action" $
      forM_ [("one", "two"), ("two", "one")] $ \(first, second) -> withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "repo"
        advanceRemote sandbox repo "theirs\n"
        places <- mapM (recorder sandbox) [first, second]
        withPath sandbox places $ \terminal -> do
          menu terminal
          rowOf terminal "repo" >>= (@?= ["repo", "main", "ok"])
          act terminal "f"
          rowOf terminal "repo" >>= (@?= ["repo", "main", "behind"]) . take 3
        calls <- C.lines <$> B.readFile (sandboxRoot sandbox </> first ++ "-calls")
        forM_ ["rev-parse", "status", "fetch"] $ \command ->
          assertBool (C.unpack command) (any ((command `elem`) . C.words) calls)
        doesFileExist (sandboxRoot sandbox </> second ++ "-calls") >>= (@?= False)
  , testCase "without git one line names the cause and the check, and every repository stays visible" $
      withSandbox $ \sandbox -> do
        many sandbox
        nothing <- place sandbox "nothing"
        withPath sandbox [nothing] $ \terminal -> do
          menu terminal
          rowsShown terminal >>= (@?= 12)
          explained sandbox terminal "Git did not start: not found or not executable on PATH. Check git --version."
  , testCase "a git that is not executable is no git" $
      withSandbox $ \sandbox -> do
        many sandbox
        unusable <- place sandbox "unusable"
        writeFile (unusable </> "git") "#!/bin/sh\nexit 0\n"
        withPath sandbox [unusable] $ \terminal -> do
          menu terminal
          explained sandbox terminal "Git did not start: not found or not executable on PATH. Check git --version."
  , testCase "a git that fails its first question keeps its own words, without an address's password" $
      withSandbox $ \sandbox -> do
        many sandbox
        broken <- place sandbox "broken"
        writeProgram (broken </> "git")
          ["#!/bin/sh", "echo 'fatal: broken installation at https://user:planted-secret@host.invalid/x' >&2", "exit 3"]
        withPath sandbox [broken] $ \terminal -> do
          menu terminal
          rowsShown terminal >>= (@?= 12)
          frame <- screen terminal
          assertBool (C.unpack frame) ("Check git --version." `B.isInfixOf` frame)
          explained sandbox terminal "fatal: broken installation at https://"
  , testCase "a longer message of git keeps its first line and the check among a dozen repositories" $
      withSandbox $ \sandbox -> do
        many sandbox
        broken <- place sandbox "broken"
        writeProgram (broken </> "git")
          [ "#!/bin/sh", "echo 'note: No developer tools were found, requesting install.' >&2"
          , "echo 'If developer tools are located at a non-default location on disk, use the switch command to specify the one that you wish to use for command line developer tools, and cancel the installation dialog.' >&2"
          , "echo 'See the manual page for more details.' >&2", "exit 1" ]
        withPath sandbox [broken] $ \terminal -> do
          menu terminal
          rowsShown terminal >>= (@?= 12)
          settled terminal ["note: No developer tools were found, requesting install.\n", "Check git --version.\n"]
  , testCase "a refusal of our own at the first question says nothing about git" $
      withSandbox $ \sandbox -> do
        many sandbox
        self <- getExecutablePath  -- becomes the product with its children ignored, which not every shell can pass on
        withPathBy ("/bin/stty rows 24 cols 80 && set -- '" ++ self ++ "' --ignoring-children \"$@\"") sandbox [sandboxRoot sandbox </> "bin"] $ \terminal -> do
          menu terminal
          settled terminal ["Cannot keep ownership of child processes"]
          readDetails terminal ["Cannot keep ownership of child processes"]
          written <- transcript terminal
          forM_ ["git --version", "git on your PATH", "Git did not start"] $ \text ->
            assertBool ("advice about git: " ++ C.unpack text) (not (text `B.isInfixOf` written))
  , testCase "a Manual failure stays on the main screen when git fails with the same words" $
      forM_ sizes $ \size -> withSandbox $ \sandbox -> do
        forM_ ["one", "two", "three", "four"] $ newRepo sandbox
        broken <- place sandbox "broken"
        writeProgram (broken </> "git") ["#!/bin/sh", "echo '" ++ missingTools ++ "' >&2", "exit 1"]
        withPathBy size sandbox [broken] $ \terminal -> do
          menu terminal
          manualByMenu terminal "case $PWD in *four) exit 0;; *three) echo other trouble >&2; exit 4;; *) git pull;; esac"
          forM_ ["at once", "after an update"] $ \moment -> do
            forM_ ["one", "two", "three"] $ \name -> told moment terminal [name, "Manual"]
            settled terminal [C.pack missingTools, "Check git --version.", "other trouble"]
            send terminal "u" >> menu terminal
  , testCase "what a publication did stays on the main screen when its push breaks git" $
      forM_ sizes $ \size -> withSandbox $ \sandbox -> do
        repositories <- mapM (newRepo sandbox) ["one", "two", "three"]
        forM_ repositories $ \repo -> write (repoPath repo) "a" "changed\n"
        breaking <- place sandbox "breaking"
        writeProgram (breaking </> "git")
          -- It fails for a repository from its push on, and for everything after the third push.
          [ "#!/bin/sh", "pushed='" ++ breaking ++ "/pushed'", "case \" $* \" in *\" push \"*) : > \"$pushed-${PWD##*/}\";; esac"
          , "if [ -e \"$pushed-${PWD##*/}\" ] || { [ -e \"$pushed-one\" ] && [ -e \"$pushed-two\" ] && [ -e \"$pushed-three\" ]; }"
          , "then echo '" ++ missingTools ++ "' >&2; exit 1; fi"
          , "exec '" ++ realGit sandbox ++ "' \"$@\"" ]
        withPathBy size sandbox [breaking] $ \terminal -> do
          menu terminal
          _ <- ask terminal "message"
          _ <- confirmed terminal
          forM_ ["at once", "after an update"] $ \moment -> do
            forM_ ["one", "two", "three"] $ \name -> told moment terminal [name <> " | Commit & Push | err"]
            outcomes <- filter (\line -> all (`B.isInfixOf` line) ["ommitted", "push failed, remote state unknown"]) . C.lines <$> screen terminal
            assertBool (moment ++ ": " ++ show outcomes) (length outcomes >= 3)
            settled terminal ["xcrun: error: invalid", "Check git --version."]
            send terminal "u" >> menu terminal
        forM_ repositories $ \repo -> committed sandbox (repoPath repo) >>= (@?= [("a", Modified)])
  , testCase "a git that appears is used at the next update, and the line goes" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "repo"
        later <- place sandbox "later"
        withPath sandbox [later] $ \terminal -> do
          menu terminal
          rowOf terminal "repo" >>= (@?= ["repo", "failed"]) . take 2
          createSymbolicLink (realGit sandbox) (later </> "git")
          send terminal "u" >> menu terminal
          rowOf terminal "repo" >>= (@?= ["repo", "main", "ok"])
          frame <- screen terminal
          assertBool (C.unpack frame) (not ("Git did not start" `B.isInfixOf` frame))
  , testCase "an action without git says why once and changes nothing" $
      withSandbox $ \sandbox -> do
        repo <- newRepo sandbox "repo"
        _ <- newRepo sandbox "other"
        before <- snapshot sandbox (repoPath repo)
        nothing <- place sandbox "nothing"
        withPath sandbox [nothing] $ \terminal -> do
          menu terminal
          act terminal "f"
          frame <- screen terminal
          length (filter ("Git did not start" `B.isInfixOf`) (C.lines frame)) @?= 1
          readDetails terminal ["Not started. Git did not start"]
        snapshot sandbox (repoPath repo) >>= assertUnchanged "a Fetch that could not start" before
  , testCase "help, version and a start without a refresh need no git" $
      withSandbox $ \sandbox -> do
        _ <- newRepo sandbox "repo"
        nothing <- place sandbox "nothing"
        program <- productExecutable
        forM_ ["--help", "--version"] $ \option -> do
          (code, out, err) <- readCreateProcessWithExitCode
            (fixtureProcess program [option]) { env = Just (withoutGit sandbox [nothing]), cwd = Just (sandboxRoot sandbox) } ""
          (code, null out, err) @?= (ExitSuccess, False, "" :: String)
        withProductOn sandbox (withoutGit sandbox [nothing]) (scanRoot sandbox) ["--no-startup-refresh"] $ \terminal -> do
          menu terminal
          rowOf terminal "repo" >>= (@?= ["repo", "not", "read"]) . take 3
          frame <- screen terminal
          assertBool (C.unpack frame) (not ("Git did not start" `B.isInfixOf` frame))
  ]
  where
    sizes = ["/bin/stty rows 24 cols 80", "/bin/stty rows 60 cols 120"]
    missingTools = "xcrun: error: invalid active developer path (/Library/Developer/Tools), missing xcrun"
    told moment terminal texts = do
      frame <- screen terminal
      assertBool (moment ++ ", " ++ show texts ++ " is not on the screen:\n" ++ C.unpack frame) $
        any (\line -> all (`B.isInfixOf` line) texts) (C.lines frame)
    many sandbox = do
      first <- repoPath <$> newRepo sandbox "repo-01"
      forM_ [2 .. 12 :: Int] $ \number -> void $
        readCreateProcessWithExitCode (fixtureProcess "/bin/cp" ["-R", first, scanRoot sandbox </> "repo-" ++ two number]) ""
    two number = if number < 10 then '0' : show number else show number

-- | A new directory for PATH.
place :: Sandbox -> String -> IO FilePath
place sandbox name = do
  let directory = sandboxRoot sandbox </> "path-" ++ name
  createDirectory directory
  setFileMode directory 0o755
  return directory

-- | A git that writes down its calls and becomes the real one.
recorder :: Sandbox -> String -> IO FilePath
recorder sandbox name = do
  directory <- place sandbox name
  writeProgram (directory </> "git")
    [ "#!/bin/sh", "echo \"$*\" >> '" ++ sandboxRoot sandbox </> name ++ "-calls'", "exec '" ++ realGit sandbox ++ "' \"$@\"" ]
  return directory

-- | The product's environment with these directories first on PATH and no directory that has a git of its own.
withoutGit :: Sandbox -> [FilePath] -> [(String, String)]
withoutGit sandbox directories =
  ("PATH", foldr (\directory rest -> directory ++ ":" ++ rest) (sandboxRoot sandbox </> "no-such-directory") directories)
    : ("PLANTED", "planted-secret") : filter ((/= "PATH") . fst) (productEnvironment sandbox)

-- | The product on a terminal of 24 lines and 80 columns, with this PATH.
withPath :: Sandbox -> [FilePath] -> (Terminal -> IO a) -> IO a
withPath = withPathBy "/bin/stty rows 24 cols 80"

-- | The same after these words of the shell that starts it.
withPathBy :: String -> Sandbox -> [FilePath] -> (Terminal -> IO a) -> IO a
withPathBy preparing sandbox directories action = do
  program <- productExecutable
  let environment = withoutGit sandbox directories
  forM_ directories $ requireInside sandbox "PATH"
  requireSafeRepositories sandbox environment (scanRoot sandbox)
  onTerminal environment (sandboxRoot sandbox) "/bin/sh"
    ["-c", preparing ++ " && exec \"$@\"", "sh", program, "--path", scanRoot sandbox] action

rowsShown :: Terminal -> IO Int
rowsShown terminal = length <$> (screen terminal >>= numberedRows)

-- | The cause stands once on the main screen, on one line of the terminal. The details add whose Git it is. Neither says
-- anything of the environment.
explained :: Sandbox -> Terminal -> ByteString -> Assertion
explained sandbox terminal cause = do
  frame <- screen terminal
  let telling = filter (cause `B.isInfixOf`) (C.lines frame)
  assertBool (C.unpack frame) (length telling == 1 && all ((<= 80) . B.length) telling)
  readDetails terminal [cause, "RepoConductor uses the git on your PATH. It is installed separately."]
  written <- transcript terminal
  forM_ ["planted-secret", C.pack (sandboxRoot sandbox </> "path-"), "PATH=", "excluded", "allowed directory"] $ \text ->
    unless (not (text `B.isInfixOf` written)) $ assertFailure ("the screen shows " ++ C.unpack text)
