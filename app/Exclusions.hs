{-# LANGUAGE OverloadedStrings #-}

-- | The settings are fixed for the scan. The directories their names
-- identify can change, including one which did not exist at startup.
module Exclusions
  ( Rules, startupConfig, none, active, spellings, load, validate, inspect, excluded, permit, require, requireDirectory, refusal
  , LinkUse(..), permitFile, requireFile, permitDirectory ) where

import Control.Exception (IOException, bracket, bracketOnError, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import Data.Char (isDigit)
import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import FileNames (fileName)
import OS (getConfigPath)
import Publish.Text (Charset(AsciiOnly), pathBytes, showName)
import System.Directory (getHomeDirectory)
import System.FilePath ((</>), dropTrailingPathSeparator, isAbsolute, takeDirectory, takeFileName)
import System.IO (hClose)
import System.IO.Error (ioeGetErrorString)
import System.Posix.Files
import System.Posix.IO (closeFd, fdToHandle)
import System.Posix.Types (DeviceID, FileID)
import Tags.Native (openInput, realPath)
import Tags.Store (ConfigFile, configFile, entry)
import qualified Toml

data Rules = Rules [FilePath] [FilePath] (Maybe ConfigFile)

startupConfig :: Rules -> Maybe ConfigFile
startupConfig (Rules _ _ config) = config

none :: Rules
none = Rules [] [] Nothing

active :: Rules -> Bool
active (Rules paths _ _) = not (null paths)

-- Retain both the configured and resolved spellings of known competitors.
spellings :: Rules -> IO [FilePath]
spellings (Rules paths resolved _) = do
  -- A configured alias may have moved or acquired a destination.
  current <- attempt (mapM rootIdentity paths)
  case current of
    Left _ -> fail "Cannot check discovery exclusions"
    Right now -> return (paths ++ resolved ++ map fst (catMaybes now))

attempt :: IO a -> IO (Either IOException a)
attempt = try

-- No source text in errors. A parser diagnostic can quote keys or values.
settings :: B.ByteString -> Either String [T.Text]
settings bytes = do
  text <- either (const (Left "expected UTF-8")) Right (T.decodeUtf8' bytes)
  Toml.MkTable root <- either syntax Right (Toml.parse text)
  case M.toList root of
    [] -> Right []
    [("discovery", (_, Toml.Table' _ (Toml.MkTable table)))] -> case M.toList table of
      [] -> Right []
      [("ignored_paths", (_, Toml.List' _ paths))] -> mapM string paths
      [("ignored_paths", _)] -> Left "discovery.ignored_paths must be an array of strings"
      _ -> Left "only ignored_paths is allowed in [discovery]"
    [("discovery", _)] -> Left "discovery must be a table"
    _ -> Left "only the [discovery] table is allowed"
  where
    syntax reason = Left ("invalid TOML at " ++ takeWhile (\c -> isDigit c || c == ':') reason
                          ++ " check syntax and duplicate keys")
    string (Toml.Text' _ value) = Right value
    string _ = Left "each discovery.ignored_paths entry must be a string"

-- Let the filesystem traverse links before '..'. Only peel a missing
-- suffix on ENOENT. A dangling link is an existing entry whose target
-- cannot be checked, never a future path.
locate :: FilePath -> IO (FilePath, FileStatus, Bool)
locate path = findParent (dropTrailingPathSeparator path) False
  where
    findParent p missing = do
      found <- entry p
      case found of
        Just _ -> do
          status <- getFileStatus p
          when (missing && not (isDirectory status)) (fail "parent is not a directory")
          resolved <- realPath p
          return (resolved, status, missing)
        Nothing -> do
          let parent = takeDirectory p
          when (takeFileName p == ".." || p == parent) (fail "cannot resolve parent traversal")
          findParent parent True

readConfig :: FilePath -> IO (B.ByteString, Maybe ConfigFile)
readConfig path = do
  (resolved, status, missing) <- locate path
  if missing then return (B.empty,Nothing) else do
    unless (isRegularFile status) (fail "expected a regular configuration file")
    let acquire = bracketOnError (openInput resolved) closeFd $ \fd -> do
          opened <- getFdStatus fd
          unless (isRegularFile opened && identity status == identity opened) (fail "configuration file changed")
          fdToHandle fd
    bytes <- bracket acquire hClose B.hGetContents
    return (bytes,Just (configFile resolved status))

load :: IO (Either String Rules)
load = do
  location <- attempt (getConfigPath ("repoconductor" </> "config.toml"))
  case location of
    Left _ -> return (Left "Cannot locate ~/.config/repoconductor/config.toml")
    Right path -> do
      result <- attempt $ do
        (bytes,source) <- readConfig path
        values <- either fail return (settings bytes)
        home <- getHomeDirectory
        paths <- mapM (expand home) values
        Rules names resolved _ <- validate paths
        return (Rules names resolved source)
      let failure why = Left ("Cannot use " ++ showName AsciiOnly (pathBytes path)
                              ++ ": " ++ showName AsciiOnly (pathBytes (ioeGetErrorString why)))
      return (either failure Right result)
  where
    expand home value
      | T.any (== '\0') value = fail "NUL in discovery.ignored_paths"
      | Just suffix <- T.stripPrefix "~/" value = (home ++) <$> native ("/" <> suffix)
      | T.isPrefixOf "/" value = native value
      | otherwise = fail "discovery.ignored_paths requires absolute paths or ~/"
    native text = fileName (T.encodeUtf8 text) >>= maybe (fail "cannot represent discovery.ignored_paths exactly") return

validate :: [FilePath] -> IO Rules
validate paths = do
  resolved <- mapM check (zip [1 :: Int ..] paths)
  return (Rules (nub paths) (catMaybes resolved) Nothing)
  where
    check (i, path) = do
      result <- attempt (rootIdentity path)
      case result of
        Left why -> fail ("discovery.ignored_paths entry " ++ show i ++ ": " ++ ioeGetErrorString why)
        Right found -> return (fst <$> found)

identity :: FileStatus -> (DeviceID, FileID)
identity status = (deviceID status, fileID status)

rootIdentity :: FilePath -> IO (Maybe (FilePath, (DeviceID, FileID)))
rootIdentity path = do
  unless (isAbsolute path && notElem '\0' path) (fail "expected an absolute directory")
  (resolved, status, missing) <- locate path
  unless (isDirectory status) (fail "expected a directory")
  return (if missing then Nothing else Just (resolved, identity status))

-- Check each real ancestor, including the target. For a file or a
-- currently absent path, check its containing directory too.
excluded :: Rules -> FilePath -> IO (Either String Bool)
excluded rules path = fmap fst <$> inspect rules path

-- An excluded directory can still be a competing spelling for an old
-- tag. Report the name already resolved for this decision, never the
-- parent of a missing path and never a tag identity.
inspect :: Rules -> FilePath -> IO (Either String (Bool, Maybe FilePath))
inspect (Rules [] _ _) _ = return (Right (False, Nothing))
inspect (Rules paths _ _) path = do
  result <- attempt $ do
    roots <- map snd . catMaybes <$> mapM rootIdentity paths
    (resolved, status, missing) <- locate path
    let walk p here
          | elem (identity here) roots = return True
          | p == parent = return False
          | otherwise = getFileStatus parent >>= walk parent
          where parent = takeDirectory p
    ignored <- walk resolved status
    return (ignored, if missing || not (isDirectory status) then Nothing else Just resolved)
  return (either (const (Left "Cannot check discovery exclusions")) Right result)

refusal :: String
refusal = "Refused by discovery exclusions"

permit :: Rules -> FilePath -> IO (Either String ())
permit rules path = do
  match <- excluded rules path
  return (match >>= \ignored -> when ignored (Left refusal))

require :: Rules -> FilePath -> IO ()
require rules path = permit rules path >>= either fail return

-- A missing suffix can describe an optional input, never a launch cwd.
requireDirectory :: Rules -> FilePath -> IO ()
requireDirectory rules path = when (active rules) $ do
  require rules path
  status <- getFileStatus path
  unless (isDirectory status) (fail refusal)

permitDirectory :: Rules -> FilePath -> IO (Either String ())
permitDirectory rules path = do
  result <- attempt (requireDirectory rules path)
  return (either (const (Left refusal)) Right result)

-- An entry in an excluded directory cannot become readable by pointing
-- out of it. Conversely update-index records a symlink itself.
data LinkUse = FollowLink | LinkEntry

requireFile :: Rules -> LinkUse -> FilePath -> IO ()
requireFile rules use path = when (active rules) $ do
  when (null path || elem '\0' path) (fail refusal)
  let name = dropTrailingPathSeparator path
  unless (elem (takeFileName name) [".", ".."]) (require rules (takeDirectory name))
  case use of
    FollowLink -> require rules path
    LinkEntry -> do
      found <- entry path
      unless (maybe False isSymbolicLink found) (require rules path)

permitFile :: Rules -> LinkUse -> FilePath -> IO (Either String ())
permitFile rules use path = do
  result <- attempt (requireFile rules use path)
  return (either (const (Left refusal)) Right result)
