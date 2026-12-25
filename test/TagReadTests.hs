{-# LANGUAGE OverloadedStrings #-}

-- | Read through the executable. Every window has a private HOME and a
-- recorder on Git's path. Compare the files while the window is still open,
-- so a write followed by cleanup on exit cannot look like a read.
module TagReadTests (tagReadTests) where

import Control.Exception (bracket_)
import Control.Monad (forM_, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import qualified Data.Text.Encoding as T
import Publish.Text (pathBytes)
import Sandbox
import System.Directory (createDirectory, createDirectoryIfMissing, listDirectory, renameDirectory)
import System.Exit (ExitCode(..))
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO.Error (isDoesNotExistError, isPermissionError, tryIOError)
import System.Posix.Files
import Terminal
import TerminalTests (addDashboardTag, clearFilters, filterBy, menu, refreshes, settled, withProductOn)
import Test.Tasty
import Test.Tasty.HUnit

store :: Sandbox -> FilePath
store box = home box </> ".config/repoconductor/tags.shi"

-- Do not restore or compare filesystem-managed atime. Include the parent
-- directories, file identities and high-resolution mtime and ctime.
inventory :: Sandbox -> IO [(FilePath,String,Maybe ByteString)]
inventory box = walk (home box)
  where
    walk path = do
      requireInside box "tag fixture" path
      s <- getSymbolicLinkStatus path
      let metadata = show (deviceID s, fileID s, fileMode s, fileOwner s, fileGroup s,
                           linkCount s, fileSize s, modificationTimeHiRes s, statusChangeTimeHiRes s)
      content <- if isRegularFile s then do
          readBack <- tryIOError (B.readFile path)
          case readBack of
            Right bytes -> return (Just bytes)
            Left e | isPermissionError e -> return Nothing
                   | otherwise -> ioError e
        else if isSymbolicLink s then Just . pathBytes <$> readSymbolicLink path else return Nothing
      children <- if isDirectory s then do
          names <- sort <$> listDirectory path
          concat <$> mapM (walk . (path </>)) names
        else return []
      return ((path,metadata,content) : children)

type Rows = [(ByteString,[ByteString])]

rows :: Terminal -> Bool -> Rows -> Assertion
rows terminal refresh expected = do
  frame <- screen terminal
  let actual = map C.words (takeWhile (not . B.null) (drop 4 (C.lines frame)))
      status = if refresh then ["main","ok"] else ["not","read","?","?","?"]
  assertEqual (C.unpack frame) [name : status ++ labels | (name,labels) <- expected] actual

-- Look up a negative term absent from every fixture. Unknown labels must
-- never become a reason to run an action, even when the term is negative.
inspect :: Sandbox -> String -> FilePath -> Bool -> Rows -> (Terminal -> Assertion) -> Assertion
inspect box locale root refresh expected extra = do
  requireInside box "scan argument" (if isAbsolute root then root else sandboxRoot box </> root)
  requireInside box "tag path" (store box)
  before <- inventory box
  let unchanged = inventory box >>= assertEqual ("HOME changed at " ++ root) before
  forgetCalls box
  withProductOn box [("LC_ALL", locale)] root ["--no-startup-refresh" | not refresh] $ \terminal -> do
    menu terminal
    rows terminal refresh expected
    if refresh then do
        calls <- refreshes box
        length calls @?= length expected
        forgetCalls box
      else recordedCalls box >>= (@?= [])
    unchanged
    filterBy terminal "t" "!z"
    rows terminal refresh (filter ((/= ["?"]) . snd) expected)
    unchanged
    clearFilters terminal
    rows terminal refresh expected
    extra terminal
    unchanged
    send terminal "q"
    waitExit terminal >>= (@?= ExitSuccess)
  recordedCalls box >>= (@?= [])
  unchanged

putStore :: Sandbox -> ByteString -> IO ()
putStore box bytes = do
  requireInside box "tag fixture" (store box)
  createDirectoryIfMissing True (takeDirectory (store box))
  B.writeFile (store box) bytes

-- Exercise the ordinary add prompt, then dismiss the notice and verify the
-- dashboard is still usable. The surrounding inspection checks every byte.
refusal :: Terminal -> Assertion
refusal terminal = do
  addDashboardTag terminal "never"
  settled terminal ["Tags not saved"]
  filterBy terminal "t" "!z"
  settled terminal ["Tags unavailable"]

badInput :: Sandbox -> Bool -> ByteString -> Assertion
badInput box refresh why =
  inspect box "C" (scanRoot box) refresh [("repo",["?"])] $ \terminal -> do
    settled terminal ["Tags unavailable", why]
    refusal terminal

-- Establish labels with the product itself before launching other windows.
add :: Sandbox -> FilePath -> ByteString -> Assertion
add box root label = do
  requireInside box "tag path" (store box)
  forgetCalls box
  withProductOn box [] root ["--no-startup-refresh"] $ \terminal -> do
    menu terminal
    addDashboardTag terminal label
    rows terminal False [("repo",[label])]
    send terminal "q"
    waitExit terminal >>= (@?= ExitSuccess)
  recordedCalls box >>= (@?= [])

tagReadTests :: TestTree
tagReadTests = testGroup "tag reads"
  [ testCase "missing configuration stays absent across a scan and a subset" $ withSandbox $ \box -> do
      repo <- newRepo box "repo"
      void (newRepo box "other")
      listDirectory (home box) >>= (@?= [])
      inspect box "C" (scanRoot box) True [("other",[]),("repo",[])] $ \terminal -> do
        filterBy terminal "t" "red"
        rows terminal True []
      inspect box "C" (repoPath repo) False [("repo",[])] (const (return ()))
      listDirectory (home box) >>= (@?= [])
  , testCase "old writers leave unconfirmed labels and outside records untouched in both locales" $
      withSandbox $ \box -> do
        repo <- newRepo box "repo"
        void (newRepo box "other")
        -- v0.2.0 joined slash fields and v1.0.0 used show. The latter
        -- absolute tuple also has a possible slash interpretation.
        let slash = T.encodeUtf8 "repo/red/red/á//a|b/a/b/\r\nother/\noutside/save\n"
            tuple = C.pack (unlines
              [show (repoPath repo, ["red","red","á","","a|b","a/b","\n","\ESC","\""] :: [String])
              ,show ("other" :: String, [] :: [String]), show ("outside" :: String, ["save"] :: [String])])
            pending terminal = do
              settled terminal ["Tags unavailable", "review"]
              filterBy terminal "t" "red"
              rows terminal False []
        forM_ [slash, tuple] $ \input -> do
          putStore box input
          forM_ ["C","en_US.UTF-8"] $ \locale -> do
            inspect box locale (scanRoot box) False [("other",[]),("repo",["?"])] pending
            inspect box locale (repoPath repo) True [("repo",["?"])] $ \terminal ->
              settled terminal ["Tags unavailable", "review"]
  , testCase "conversion and a read-only symlink target survive a relaunch and failed edit" $
      withSandbox $ \box -> do
        void (newRepo box "repo")
        putStore box "outside/keep\n"
        add box (scanRoot box) "red"
        bytes <- B.readFile (store box)
        assertBool "conversion lost the outside record"
          ("RepoConductor tags 1\nPending Slash \"outside\" [\"keep\"]\n" `B.isPrefixOf` bytes)
        let target = home box </> "shared"
        rename (store box) target
        createSymbolicLink target (store box)
        setFileMode target 0o400
        inspect box "en_US.UTF-8" (scanRoot box) True [("repo",["red"])] $ \terminal -> do
          filterBy terminal "t" "RED"
          rows terminal True [("repo",["red"])]
          clearFilters terminal
          addDashboardTag terminal "never"
          settled terminal ["Tags not saved", "read-only"]
          filterBy terminal "t" "red"
          rows terminal True [("repo",["red"])]
          settled terminal ["Tags not saved"]
  , testCase "bad records protect the entire file on startup, lookup and add" $ withSandbox $ \box -> do
      repo <- newRepo box "repo"
      let outside = "outside/save\n"
          bad = [ (outside <> "bare\n", "unsupported")
                , (outside <> "(\"cut/looks-like-a-tag\n", "ambiguous")
                , (outside <> "(" <> C.pack (show (repoPath repo)) <> ",[\"cut\n", "ambiguous")
                , (outside <> "repo/red", "missing final LF")
                , (outside <> "repo/red\nrepo/red\n", "duplicate tag key")
                , (outside <> "repo/\xff\n", "invalid UTF-8")
                , ("RepoConductor tags 2\nEnd 0\n", "unsupported")
                , ("RepoConductor tags 1\nPending Slash \"outside\" [\"save\"]\n", "incomplete tags file") ]
      forM_ bad $ \(bytes, why) -> do
        putStore box bytes
        badInput box (why == "duplicate tag key") why
        B.readFile (store box) >>= (@?= bytes)
  , testCase "unreadable stores remain intact and cannot be edited" $ withSandbox $ \box -> do
      void (newRepo box "repo")
      putStore box "repo/private\noutside/save\n"
      let file = store box
      bracket_ (setFileMode file 0) (setFileMode file 0o600) $ do
        denied <- tryIOError (B.readFile file)
        assertBool "expected a real permissions failure" (either isPermissionError (const False) denied)
        badInput box False "permission denied"
      B.readFile file >>= (@?= "repo/private\noutside/save\n")
  , testCase "directories and FIFOs neither block startup nor become writable stores" $ withSandbox $ \box -> do
      void (newRepo box "repo")
      createDirectoryIfMissing True (store box)
      badInput box False "regular tags file"
      rename (store box) (store box ++ "-directory")
      createNamedPipe (store box) 0o600
      badInput box False "regular tags file"
  , testCase "spelling, case and symlink then parent follow the selected directory" $ withSandbox $ \box -> do
      void (newRepo box "alpha/repo")
      void (newRepo box "beta/repo")
      let a = scanRoot box </> "alpha"
          b = scanRoot box </> "beta"
          otherCase = scanRoot box </> "ALPHA"
          link = b </> "jump"
          alias = sandboxRoot box </> "alias"
          blue root = inspect box "C" root False [("repo",["blue"])] (const (return ()))
      add box a "blue"
      add box b "red"
      createDirectory (a </> "inner")
      createSymbolicLink (a </> "inner") link
      createSymbolicLink a alias
      requireInside box "alias target" link
      forM_ [a, "work/alpha", a ++ "/", a </> ".", a </> "inner/..", link </> "..", alias] blue
      variant <- tryIOError (getFileStatus otherCase)
      case variant of
        Right status -> do
          actual <- getFileStatus a
          (deviceID status, fileID status) @?= (deviceID actual, fileID actual)
          blue otherCase
        Left e | isDoesNotExistError e -> do
          void (newRepo box "ALPHA/repo")
          inspect box "C" otherCase False [("repo",[])] (const (return ()))
        Left e -> ioError e
      removeLink alias
      createSymbolicLink b alias
      inspect box "C" alias False [("repo",["red"])] (const (return ()))
      blue a
  , testCase "a missing owner survives another edit and a replacement stays unresolved through an alias" $
      withSandbox $ \box -> do
        a <- repoPath <$> newRepo box "one/repo"
        b <- repoPath <$> newRepo box "two/repo"
        let held = sandboxRoot box </> "held"
            alias = sandboxRoot box </> "alias"
        add box a "red"
        renameDirectory a held
        add box b "blue"
        renameDirectory b a
        createSymbolicLink (takeDirectory a) alias
        inspect box "C" alias False [("repo",["?"])] $ \terminal ->
          settled terminal ["Tags unavailable", "directory changed"]
        renameDirectory a b
        renameDirectory held a
        inspect box "C" alias False [("repo",["red"])] (const (return ()))
        inspect box "C" b False [("repo",["blue"])] (const (return ()))
  , testCase "a linked worktree has its own labels across disjoint scans" $ withSandbox $ \box -> do
      mainRepo <- newRepo box "main/repo"
      let linked = scanRoot box </> "linked/repo"
      requireInside box "linked worktree" linked
      void (fixtureGit box (repoPath mainRepo) ["worktree","add","-q","--detach",linked])
      add box (repoPath mainRepo) "red"
      inspect box "C" linked False [("repo",[])] (const (return ()))
      add box linked "blue"
      inspect box "C" (repoPath mainRepo) False [("repo",["red"])] (const (return ()))
      inspect box "C" linked False [("repo",["blue"])] (const (return ()))
  ]
