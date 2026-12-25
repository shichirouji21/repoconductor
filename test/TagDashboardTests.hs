{-# LANGUAGE OverloadedStrings #-}

module TagDashboardTests (tagDashboardTests) where

import Control.Monad (forM_, when, filterM)
import Control.Exception (bracket_)
import Publish.Model (ChangeKind(Modified))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Sandbox
import System.Directory
import System.FilePath ((</>),takeDirectory,takeFileName)
import System.Info (os)
import System.Posix.Files (createSymbolicLink,rename)
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

tagDashboardTests :: TestTree
tagDashboardTests = testGroup "tag dashboard"
  [ testCase "old labels require a fresh decision in T" $ withSandbox $ \box -> do
      _ <- newRepo box "one"
      let f = store box
      createDirectoryIfMissing True (takeDirectory f)
      B.writeFile f "one/archive\n"
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        send t "t" >> waitFor t "(A)dd" >> waitKeyRead t
        view <- screen t
        assertBool (C.unpack view) ("(V)iew" `B.isInfixOf` view)
        send t "vy"
        ready t
        send t "n" >> menu t
        B.readFile f >>= (@?= "one/archive\n")
        recordedCalls box >>= (@?= [])
        review t
        send t "y" >> menu t
        rowOf t "one" >>= assertElem "archive"
        recordedCalls box >>= (@?= [])
  , testCase "a filtered manual command cannot transfer through a retargeted link" $
      pair $ \box link a b -> withProductOn box [] link ["--no-startup-refresh"] $ \t -> do
        menu t
        addDashboardTag t "archive"
        filterBy t "t" "arc"
        moveRoot link b
        manualByMenu t "printf wrong > should-not-start"
        forM_ [a,b] $ \repo -> doesPathExist (repoPath repo </> "should-not-start") >>= (@?= False)
        settled t ["Tags unavailable","directory changed"]
  , testCase "ordered edits, exact names and counts follow one frozen selection" $ withSandbox $ \box -> do
      a <- newRepo box "one"
      b <- newRepo box "two"
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        addDashboardTag t "Core"
        filterBy t "n" "one"
        addDashboardTag t "Beta"
        addDashboardTag t "Beta"
        rowOf t "one" >>= assertElem "Core|Beta"
        clearFilters t
        filterBy t "t" "coRE !be"
        counts t 1 2
        rowOf t "two" >>= assertElem "Core"
        addDashboardTag t "Beta"
        counts t 0 2
        unchanged <- B.readFile (store box)
        addDashboardTag t "never"
        B.readFile (store box) >>= (@?= unchanged)
        clearFilters t
        filterBy t "n" "one"
        remove t "beta"
        rowOf t "one" >>= assertElem "Core|Beta"
        remove t "Core"
        rowOf t "one" >>= assertElem "Beta"
        clearTags t
        clearFilters t
        filterBy t "t" "beta core"
        counts t 1 2
        rowOf t "two" >>= assertElem "Core|Beta"
        recordedCalls box >>= (@?= [])
        manualByMenu t "echo selected > selected"
        doesFileExist (repoPath a </> "selected") >>= (@?= False)
        B.readFile (repoPath b </> "selected") >>= (@?= "selected\n")
        refreshes box >>= (@?= [repoPath b])
        write (repoPath a) "a" "unselected\n"
        write (repoPath b) "a" "selected\n"
        forgetCalls box
        preview <- ask t "one selected"
        about "one" preview @?= []
        assertBool (show preview) (not (null (about "two" preview)))
        send t "n" >> menu t
        writingCalls <$> recordedCalls box >>= (@?= [])
      withProduct box [] $ \t -> do
        menu t
        filterBy t "t" "!beta"
        counts t 1 2
        rowOf t "one" >>= assertElem "main"
  , testCase "pending values never select by exclusion, whitespace and bare ! still show them" $
      withSandbox $ \box -> do
        _ <- newRepo box "one"
        _ <- newRepo box "two"
        putOld box "one/unconfirmed\n"
        withProduct box ["--no-startup-refresh"] $ \t -> do
          menu t
          filterBy t "t" " ! "
          counts t 2 2
          clearFilters t
          filterBy t "t" "!archive"
          counts t 1 2
          addDashboardTag t "stable"
          rowOf t "two" >>= assertElem "stable"
          clearFilters t
          filterBy t "t" "unconfirmed"
          counts t 0 2
          clearFilters t
          counts t 2 2
          send t "t" >> waitFor t "(V)iew" >> waitKeyRead t
          send t "v" >> waitFor t "Repository number" >> waitLineRead t
          send t "1\r" >> ready t
          send t "y" >> menu t
          rowOf t "one" >>= assertElem "unconfirmed"
          rowOf t "two" >>= assertElem "stable"
          recordedCalls box >>= (@?= [])
  , testCase "ordered and empty values remain distinguishable in a review" $ withSandbox $ \box -> do
      a <- newRepo box "one"
      let alias = sandboxRoot box </> "alias"
      createSymbolicLink (repoPath a) alias
      forM_ [(["a|b"],["a","b"]),([],[""])] $ \(xs,ys) -> do
        let line path values = C.pack (show (path,values::[String]) ++ "\n")
            old = line alias xs <> line (repoPath a) ys
        putOld box old
        withProduct box ["--no-startup-refresh"] $ \t -> do
          menu t
          send t "t" >> waitFor t "(V)iew" >> waitKeyRead t
          send t "v" >> menu t
          details <- B.concat <$> linesOfDetails t
          forM_ [show xs,show ys,alias,repoPath a,"Reconcile offline"] $ \word ->
            assertBool (C.unpack details) (C.pack word `B.isInfixOf` details)
          send t "d" >> menu t
          addDashboardTag t "never"
          settled t ["Tags not saved"]
          B.readFile (store box) >>= (@?= old)
  , testCase "reviewed data changed in another window must be reviewed again" $ withSandbox $ \box -> do
      _ <- newRepo box "one"
      putOld box "one/old\n"
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        review t
        before <- screen t
        assertBool (C.unpack before) ("Pending Slash \"one\" [\"old\"]" `B.isInfixOf` before)
        putOld box "one/new\n"
        send t "y" >> menu t
        settled t ["Tags not saved", "changed"]
        B.readFile (store box) >>= (@?= "one/new\n")
        review t
        send t "y" >> menu t
        rowOf t "one" >>= assertElem "new"
  , testCase "unread suffix and an early answer do not bind old data" $ withSandbox $ \box -> do
      _ <- newRepo box "one"
      putOld box "one/old\n"
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        send t "t" >> waitFor t "(V)iew" >> waitKeyRead t
        send t "v"
        readUpTo t "y = bind"
        send t "y"
        quietFor t 150
        B.readFile (store box) >>= (@?= "one/old\n")
        when (os == "linux") (waitAnswered t)
        waitKeyRead t
        send t "n" >> menu t
        B.readFile (store box) >>= (@?= "one/old\n")
  , testCase "a compact failure persists through filtering beside an action error" $ withSandbox $ \box -> do
      _ <- newRepo box "one"
      withProductWindow 13 80 box [] $ \t -> do
        menu t
        addDashboardTag t "red"
        manualByMenu t "echo earlier-failure >&2; exit 42"
        putOld box "bad\n"
        addDashboardTag t "impossible"
        settled t ["Tags not saved","(D)etails"]
        filterBy t "t" "!archive"
        counts t 0 1
        details <- B.concat <$> linesOfDetails t
        forM_ ["Tags not saved","unsupported","Last confirmed tags [\"red\"]","earlier-failure","tags.shi"] $ \word ->
          assertBool (C.unpack details) (word `B.isInfixOf` details)
        send t "d" >> menu t
        clearFilters t
        B.readFile (store box) >>= (@?= "bad\n")
  , testCase "Update checks hidden unselected paths and keeps their causes accessible" $ withSandbox $ \box -> do
      a <- newRepo box "one"
      b <- newRepo box "two"
      replacement <- newClone box b "substitute"
      requireSafeRepositories box (productEnvironment box) replacement
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        addDashboardTag t "archive"
        filterBy t "t" "arc"
        filterBy t "n" "one"
        counts t 1 2
        renameDirectory (repoPath b) (sandboxRoot box </> "original")
        renameDirectory replacement (repoPath b)
        send t "u" >> menu t
        refreshes box >>= (@?= [repoPath a,repoPath b])
        settled t ["two | Tags unavailable","directory changed"]
        readDetails t ["two | Tags unavailable","Last confirmed tags"]
        send t "d" >> menu t
        clearFilters t
        rowOf t "two" >>= assertElem "?"
        filterBy t "t" "!blue"
        counts t 1 2
        rowOf t "one" >>= assertElem "archive"
  , testCase "a vanished owner cannot hide a prior case alias or consume an empty source" $
      withSandbox $ \box -> do
        a <- newRepo box "a/repo"
        b <- newRepo box "b/repo"
        stable <- newRepo box "stable"
        folds <- doesDirectoryExist (takeDirectory (repoPath a) </> "REPO")
        let old = if folds then "REPO/\n" else "repo/\n"
        putOld box old
        withProduct box ["--no-startup-refresh"] $ \t -> do
          menu t
          renameDirectory (repoPath b) (sandboxRoot box </> "offline")
          filterBy t "t" "!archive"
          counts t 1 3
          rowOf t "stable" >>= assertElem "not"
          addDashboardTag t "safe"
          rowOf t "stable" >>= assertElem "safe"
          clearFilters t
          saved <- B.readFile (store box)
          assertBool (C.unpack saved) ("Pending Slash" `B.isInfixOf` saved)
          filterBy t "n" "repo"
          addDashboardTag t "ambiguous"
          settled t ["Tags not saved"]
          B.readFile (store box) >>= (@?= saved)
          clearFilters t
          filterBy t "t" "safe"
          counts t 1 3
          manualByMenu t "echo yes > selected"
          doesFileExist (repoPath stable </> "selected") >>= (@?= True)
          doesFileExist (repoPath a </> "selected") >>= (@?= False)
  , testCase "a terminal closed during review gives no consent" $ withSandbox $ \box -> do
      _ <- newRepo box "one"
      putOld box "one/archive\n"
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        review t
        closeTerminal t
        _ <- waitExit t
        B.readFile (store box) >>= (@?= "one/archive\n")
  , testCase "an empty string is distinct from clearing all labels" $ withSandbox $ \box -> do
      _ <- newRepo box "one"
      withProduct box ["--no-startup-refresh"] $ \t -> do
        menu t
        addDashboardTag t ""
        addDashboardTag t "two"
        rowOf t "one" >>= assertElem "|two"
        remove t ""
        rowOf t "one" >>= assertElem "two"
        clearTags t
        rowOf t "one" >>= (@?= ["one","not","read","?","?","?"])
        recordedCalls box >>= (@?= [])
  , testGroup "dispatch" [retarget action term | action <- [BeforePreview,Again,Confirm,Refresh,Failed], term <- ["arc","!blue"]]
  , testCase "a stable alias still allows a confirmed publication" $ pair $ \box link a _ -> do
      write (repoPath a) "a" "changed\n"
      withProductOn box [] link [] $ \t -> do
        menu t
        addDashboardTag t "archive"
        filterBy t "t" "arc"
        _ <- ask t "safe"
        _ <- confirmed t
        assertPublished box a [("a",Modified)]
  , testCase "a queued worker does not inherit an earlier directory check" $ withSandbox $ \box -> do
      originals <- mapM (newRepo box) ["a","b"]
      let second = sandboxRoot box </> "alternate"
          root = sandboxRoot box </> "root"
      mapM_ (\repo -> cloneOf box (repoRemote repo) (second </> takeFileName (repoPath repo))) originals
      requireSafeRepositories box (productEnvironment box) second
      createSymbolicLink (scanRoot box) root
      withProductOn box [] root ["--jobs","1","--no-startup-refresh"] $ \t -> do
        menu t
        addDashboardTag t "archive"
        filterBy t "t" "!blue"
        promptBy t [("a","(M)anual"),("m","Command:")]
        bracket_ (holdCommand box "manual") (releaseCommand box "manual") $ do
          send t "hold-manual && echo yes > selected\r"
          _ <- waitHeld box "manual" 1
          createSymbolicLink second (root ++ "-new")
          rename (root ++ "-new") root
        menu t
        settled t ["directory changed"]
        counts t 0 2
        forM_ ["a","b"] $ \p -> doesFileExist (second </> p </> "selected") >>= (@?= False)
        ran <- filterM (\p -> doesFileExist (repoPath p </> "selected")) originals
        length ran @?= 1
        length <$> refreshes box >>= (@?= 2)
  ]

data Moment = BeforePreview | Again | Confirm | Refresh | Failed deriving (Eq,Show)

retarget :: Moment -> ByteString -> TestTree
retarget moment term = testCase (show moment ++ " with " ++ C.unpack term) $ pair $ \box link a b -> do
  forM_ [a,b] $ \repo -> write (repoPath repo) "a" "change\n"
  snapshot' <- snapshot box (repoPath b)
  withProductOn box [] link ["--no-startup-refresh"] $ \t -> do
    menu t
    addDashboardTag t "archive"
    filterBy t "t" term
    counts t 1 1
    let changed = moveRoot link b
        denied preview = do
          assertBool (C.unpack preview) ("directory changed" `B.isInfixOf` preview && "Nothing to publish" `B.isInfixOf` preview)
          recordedCalls box >>= (@?= [Call (sandboxRoot box) ["rev-parse","--local-env-vars"] | moment == BeforePreview])
          send t "n" >> menu t
    case moment of
      BeforePreview -> do
        promptBy t [("a","(C)ommit & Push"),("c","Message:")]
        changed
        send t "msg\r"
        nextQuestion t >>= denied
      Again -> do
        _ <- ask t "msg"
        forgetCalls box
        changed
        send t "u"
        nextQuestion t >>= denied
      Confirm -> do
        preview <- ask t "msg"
        assertBool (show preview) (any ("y = yes" `B.isInfixOf`) preview)
        forgetCalls box
        changed
        _ <- confirmed t
        calls <- recordedCalls box
        assertBool (show calls) (not (any (any (`elem` ["add","commit","push"]) . take 1 . callArguments) calls))
        length <$> refreshes box >>= (@?= 1)
      Refresh -> do
        changed
        send t "u" >> menu t
        length <$> refreshes box >>= (@?= 1)
      Failed -> do
        promptBy t [("a","(M)anual"),("m","Command:")]
        bracket_ (holdCommand box "manual") (releaseCommand box "manual") $ do
          send t "hold-manual; echo intentional >&2; exit 31\r"
          _ <- waitHeld box "manual" 1
          changed
        menu t
        settled t ["intentional"]
        length <$> refreshes box >>= (@?= 1)
    settled t ["Tags unavailable","directory changed"]
    counts t 0 1
    clearFilters t
    counts t 1 1
    rowOf t "selection" >>= assertElem "?"
    snapshot box (repoPath b) >>= assertUnchanged "replacement" snapshot'

nextQuestion :: Terminal -> IO ByteString
nextQuestion t = do
  waitFor t "any other key"
  when (os == "linux") (waitAnswered t)
  waitKeyRead t
  screen t

counts :: Terminal -> Int -> Int -> Assertion
counts t selected total = forM_ [("a","(M)anual"),("t","(A)dd")] $ \(key,caption) -> do
  send t key
  waitFor t caption >> waitKeyRead t
  shown <- screen t
  let expected = C.pack ("Selected: " ++ show selected ++ " of " ++ show total ++ " repositories")
  assertBool (C.unpack shown) (expected `B.isInfixOf` shown)
  send t "x" >> menu t

putOld :: Sandbox -> ByteString -> IO ()
putOld box bytes = do
  requireInside box "store" (store box)
  createDirectoryIfMissing True (takeDirectory (store box))
  B.writeFile (store box) bytes

remove :: Terminal -> ByteString -> IO ()
remove t label = do
  promptBy t [("t","(R)emove"),("r","Tag:")]
  send t (label <> "\r") >> menu t

clearTags :: Terminal -> IO ()
clearTags t = do
  send t "t" >> waitFor t "(C)lear" >> waitKeyRead t
  send t "c" >> menu t

store :: Sandbox -> FilePath
store box = home box </> ".config/repoconductor/tags.shi"

review :: Terminal -> IO ()
review t = do
  send t "t" >> waitFor t "(V)iew" >> waitKeyRead t
  send t "v"
  ready t

ready :: Terminal -> IO ()
ready t = do
  waitFor t "y = bind"
  when (os == "linux") (waitAnswered t)
  waitKeyRead t

assertElem :: ByteString -> [ByteString] -> Assertion
assertElem word row = assertBool (show (word,row)) (word `elem` row)

pair :: (Sandbox -> FilePath -> Repo -> Repo -> IO a) -> IO a
pair action = withSandbox $ \box -> do
  a <- newRepo box "one"
  second <- newClone box a "two"
  let b = a { repoPath = second }
      link = sandboxRoot box </> "selection"
  createSymbolicLink (repoPath a) link
  mapM_ (requireSafeRepositories box (productEnvironment box)) [repoPath a,repoPath b]
  action box link a b

moveRoot :: FilePath -> Repo -> IO ()
moveRoot link b = do
  createSymbolicLink (repoPath b) (link ++ "-new")
  rename (link ++ "-new") link
