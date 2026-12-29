{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Only built-in Git operations use this selection. The dashboard never
-- changes its environment or puts the archive's tools on the user's PATH.
module GitRuntime (Source(..), installed, Runtime, locate, program, sshWord, check) where

import Control.Monad (unless)
import FileNames (argument, asBytes)
import GitPolicy (Environment)
import Publish.Model (Trouble)
#ifdef REPOCONDUCTOR_ARCHIVE
import System.Environment (getExecutablePath)
#endif
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO.Error (catchIOError)
import System.Posix.Files (fileAccess, fileSize, getSymbolicLinkStatus, isDirectory, isRegularFile)
import Tags.Native (realPath)

data Source = External FilePath | Archive (IO FilePath)

installed :: Source
#ifdef REPOCONDUCTOR_ARCHIVE
installed = Archive getExecutablePath
#else
installed = External "git"
#endif

data Runtime = Runtime
  { program :: FilePath
  , sshWord :: String
  , check :: IO (Either Trouble ())
  }

locate :: Source -> Environment -> IO (Either Trouble Runtime)
locate (External name) _ = return (Right (Runtime name "ssh" (return (Right ()))))
locate (Archive executable) inherited = checked $ do
  -- Follow the dashboard link, never a link substituted for a helper.
  bin <- takeDirectory <$> (executable >>= realPath)
  let root = takeDirectory bin
      core = root </> "libexec/git-core"
      conflict (name, value) = name == "GIT_EXEC_PATH" && not (null value) && value /= core
  unless (takeFileName bin == "bin") (fail "unexpected archive layout")
  -- The runtime prefix reaches both exec and the generated SSH command.
  -- File system byte escapes need not survive the process encoding.
  exact <- asBytes root >>= argument
  return $ if ':' `elem` core then
      Left "Move the complete installation to a path without a colon."
    else if any conflict inherited then
      Left "For this invocation, unset GIT_EXEC_PATH so Git uses its bundled helpers."
    else if exact /= Just root then
      Left "Cannot pass the installation path to Git exactly in this locale. Use a UTF-8 locale."
    else Right (Runtime (core </> "git") (quote (root </> "libexec/ssh/ssh")) (intact root))

-- Git passes GIT_SSH_COMMAND to the shell. A configured command is already
-- shell input and never passes through this quoting function.
quote :: FilePath -> String
quote path = "'" ++ concatMap escape path ++ "'"
  where
    escape '\'' = "'\\''"
    escape c = [c]

checked :: IO (Either Trouble a) -> IO (Either Trouble a)
checked action = catchIOError action (const (return (Left "Reinstall the complete archive. A required Git component is missing or unusable.")))

-- Git searches the rest of PATH when a helper is missing. Check before
-- every launch, even when reusing an earlier acquisition after a preview.
-- The trusted installation must remain intact while its commands run.
intact :: FilePath -> IO (Either Trouble ())
intact root = checked $ do
  mapM_ directory ["libexec", "libexec/git-core", "libexec/ssh", "share", "share/git-core",
                   "share/git-core/templates", "share/git-core/templates/info"]
  mapM_ (file True . ("libexec/git-core" </>))
    [ "git", "git-submodule", "git-sh-i18n--envsubst", "git-upload-pack", "git-receive-pack", "git-upload-archive"
    , "git-merge-one-file", "git-merge-octopus", "git-merge-resolve"
    , "git-remote-http", "git-remote-https", "git-remote-ftp", "git-remote-ftps", "git-http-fetch", "git-http-push" ]
  mapM_ (file True) ["libexec/ssh/ssh", "libexec/ssh/ssh-sk-helper", "libexec/toybox"]
  mapM_ (file False) ["libexec/git-core/git-sh-setup", "libexec/git-core/git-sh-i18n",
                      "share/git-core/templates/description", "share/git-core/templates/info/exclude"]
  return (Right ())
  where
    directory name = do
      status <- getSymbolicLinkStatus (root </> name)
      unless (isDirectory status) (fail "expected directory")
    file executable name = do
      let path = root </> name
      status <- getSymbolicLinkStatus path
      usable <- fileAccess path True False executable
      unless (isRegularFile status && fileSize status > 0 && usable) (fail "expected usable file")
