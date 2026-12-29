{-# LANGUAGE OverloadedStrings #-}

-- Only the recorder in the private tree can return a valid inventory.
module RuntimeTests (runtimeTests, runtimeHost) where

import Capture (CommandResult(..))
import Control.Monad (forM_)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Exclusions as X
import GitRuntime (Source(..))
import Publish.Git (Git, acquire, beforeMutation, contacting, environmentOf, forAction, git, gitAction, succeeded)
import Sandbox
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameDirectory, renameFile)
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (createSymbolicLink, setFileMode)
import System.Process (CreateProcess(..), readCreateProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

type Variables = [(String, String)]

data Install = Install
  { open :: Variables -> IO (Either B.ByteString Git)
  , core :: FilePath
  , calls :: FilePath
  , root :: FilePath
  , work :: FilePath
  , variables :: Variables
  }

fixture :: String -> (Install -> Assertion) -> Assertion
fixture name use = withSandbox $ \box -> do
  let base = sandboxRoot box
      place = base </> name
      tools = place </> "libexec/git-core"
      marker = base </> "invocations"
      entry = place </> "bin/repoconductor"
      link = base </> "linked"
      put path = do
        createDirectoryIfMissing True (takeDirectory path)
        writeFile path "fixture"
        setFileMode path 0o755
      vars = ("MARK", marker) : productEnvironment box
  requireSafeRepositories box vars (scanRoot box)
  put entry
  createSymbolicLink entry link
  -- Deliberately independent of the application's list of mandatory helpers.
  mapM_ (put . (tools </>))
    [ "git-submodule", "git-sh-setup", "git-sh-i18n", "git-sh-i18n--envsubst"
    , "git-merge-one-file", "git-merge-octopus", "git-merge-resolve"
    , "git-upload-pack", "git-upload-archive", "git-receive-pack"
    , "git-remote-http", "git-remote-https", "git-remote-ftp", "git-remote-ftps"
    , "git-http-fetch", "git-http-push" ]
  mapM_ (put . (place </>))
    ["libexec/ssh/ssh", "libexec/ssh/ssh-sk-helper", "libexec/toybox",
     "share/git-core/templates/description", "share/git-core/templates/info/exclude"]
  writeProgram (tools </> "git")
    [ "#!/bin/sh"
    , "printf '%s\\n' \"$*\" >> \"$MARK\""
    , "case \"$1\" in"
    , "  rev-parse) printf '%s\\n' GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE GIT_OBJECT_DIRECTORY GIT_COMMON_DIR;;"
    , "  config) exit 1;;"
    , "  probe) exec /bin/sh -c \"$GIT_SSH_COMMAND\";;"
    , "esac" ]
  let start extra = acquire X.none (Archive (return link)) (extra ++ vars)
  use (Install start tools marker place (scanRoot box) vars)

-- Suite sets the encodings before this process sees the path.
runtimeHost :: IO ()
runtimeHost = do
  answer <- getEnvironment >>= acquire X.none (Archive (return "linked"))
  either C.putStrLn (const (putStrLn "opened")) answer

success :: Either B.ByteString a -> IO a
success = either (assertFailure . C.unpack) return

refuses :: Install -> Variables -> B.ByteString -> Assertion
refuses install extra guidance = do
  opened <- open install extra
  case opened of
    Right _ -> assertFailure "opened the private Git"
    Left reason -> do
      assertBool (C.unpack reason) (guidance `B.isInfixOf` reason)
      assertBool "diagnostic exposed a path or a value"
        (B.length reason < 160 && not (B.elem 47 reason || "private-value" `B.isInfixOf` reason))
  doesFileExist (calls install) >>= (@?= False)

runtimeTests :: TestTree
runtimeTests = testGroup "archive Git"
  [ testCase "linked entry, inventory, quoted default SSH and mixed recursion" $
      fixture "a user's 50% tree 雪" $ \install -> do
        let path = root install </> "libexec/ssh/ssh"
        writeProgram path ["#!/bin/sh", "printf 'ssh %s\\n' \"$*\" >> \"$MARK\""]
        forM_ [[], [("GIT_EXEC_PATH","")], [("GIT_EXEC_PATH",core install)]] $ \extra -> do
          how <- open install extra >>= success
          active <- forAction how (work install) >>= success
          environmentOf active "GIT_SSH" @?= Nothing
          result <- git active (work install) ["probe"]
          assertBool "private default command failed" (succeeded result)
          mixed <- contacting False [] active
          environmentOf mixed "GIT_SSH_COMMAND" @?= Nothing
          seen <- lines <$> readFile (calls install)
          take 1 seen @?= ["rev-parse --local-env-vars"]
          drop 2 seen @?= ["probe","ssh -oBatchMode=yes"]
          removeFile (calls install)
  , testCase "honor explicit SSH commands, including empty settings" $
      fixture "configured" $ \install ->
        forM_ [("GIT_SSH_COMMAND",""),("GIT_SSH_COMMAND","/usr/bin/ssh"),("GIT_SSH",""),("GIT_SSH","custom"),("GIT_SSH_VARIANT","simple")] $ \setting -> do
          how <- open install [setting] >>= success
          active <- forAction how (work install) >>= success
          mixed <- contacting False [] active
          forM_ [active, mixed] $ \chosen -> do
            environmentOf chosen (fst setting) @?= Just (snd setting)
            environmentOf chosen "GIT_SSH_COMMAND" @?= lookup "GIT_SSH_COMMAND" [setting]
  , testCase "foreign or differently spelled helper directory blocks inventory" $
      fixture "private-value" $ \install ->
        forM_ ["private-value", core install ++ "/", core install ++ "/.", " "] $ \value ->
          refuses install [("GIT_EXEC_PATH",value)] "unset GIT_EXEC_PATH"
  , testCase "a colon in the resolved installation blocks inventory" $
      fixture "private:value" $ \install -> refuses install [] "Move the complete installation"
  , testCase "a lossy encoding cannot select a different tree" $
      fixture "private-雪" $ \install -> do
        let base = takeDirectory (root install)
            wrong = base </> "private-/libexec/git-core/git"
        createDirectoryIfMissing True (takeDirectory wrong)
        writeProgram wrong ["#!/bin/sh", "echo wrong >> \"$MARK\""]
        self <- getExecutablePath
        let tryEncoding encoding = do
              let env' = ("REPOCONDUCTOR_SUITE_ENCODING",encoding) : variables install
              (code,out,err) <- readCreateProcessWithExitCode
                (fixtureProcess self ["--runtime-host"]) { cwd = Just base, env = Just env' } ""
              (code,err) @?= (ExitSuccess,"")
              return out
        tryEncoding "ASCII" >>= (@?= "Cannot pass the installation path to Git exactly in this locale. Use a UTF-8 locale.\n")
        doesFileExist (calls install) >>= (@?= False)
        tryEncoding "UTF-8" >>= (@?= "opened\n")
        readFile (calls install) >>= (@?= "rev-parse --local-env-vars\n")
  , testCase "a link replacing a private directory cannot supply helpers" $
      fixture "redirected" $ \install -> do
        let saved = root install </> "moved"
        renameDirectory (core install) saved
        createSymbolicLink saved (core install)
        refuses install [] "Reinstall"
  , testCase "missing, linked and non-executable tools block inventory" $
      fixture "private-value" $ \install -> do
        let helper = core install </> "git-remote-https"
            moved = root install </> "elsewhere"
            check = refuses install [] "Reinstall"
        renameFile helper moved
        check
        createSymbolicLink moved helper
        check
        removeFile helper
        renameFile moved helper
        setFileMode helper 0o644
        check
  , testCase "a missing component after acquisition blocks both reads and mutations" $
      fixture "incomplete" $ \install -> do
        how <- open install [] >>= success
        let missing path = do
              let saved = root install </> "saved"
              renameFile path saved
              forM_ [git how (work install) ["read"], gitAction how (work install) ["write"] ""] $ \action -> do
                result <- action
                case result of
                  LaunchFailed _ -> return ()
                  _ -> assertFailure "a command ran using an incomplete installation"
              renameFile saved path
        mapM_ (missing . (root install </>))
          ["libexec/ssh/ssh", "libexec/ssh/ssh-sk-helper", "libexec/toybox",
           "share/git-core/templates/info/exclude", "libexec/git-core/git-sh-setup",
           "libexec/git-core/git-submodule", "libexec/git-core/git-merge-one-file"]
        let afterWait = beforeMutation (Right () <$ removeFile (core install </> "git-upload-pack")) how
        result <- gitAction afterWait (work install) ["write"] ""
        case result of
          LaunchFailed _ -> return ()
          _ -> assertFailure "a helper disappeared during preflight"
        readFile (calls install) >>= (@?= "rev-parse --local-env-vars\n")
  ]
