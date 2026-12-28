{-# LANGUAGE OverloadedStrings #-}

module TagStoreTests (tagStoreTests) where

import Control.Exception (bracket, bracket_, finally, throwIO, AsyncException(ThreadKilled), try, IOException)
import Control.Monad (forM_, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Bits ((.&.))
import Data.IORef
import Data.List (isPrefixOf, isInfixOf)
import qualified Data.Map.Strict as M
import GHC.Clock (getMonotonicTime)
import Dashboard (TagEdit(..))
import Sandbox
import System.Directory hiding (isSymbolicLink)
import System.FilePath
import System.Posix.Files
import qualified Exclusions as X
import Taggy
import Tags.Format
import System.Posix.IO (closeFd)
import qualified Tags.Names as Names
import qualified Data.Set as S
import Tags.Native (fingerprint, openInput, openDirectory, syncFile, tryLock)
import Tags.Store
import Test.Tasty hiding (after)
import Test.Tasty.HUnit

tagStoreTests :: TestTree
tagStoreTests = testGroup "tag storage" [inputs, ownership, publication, separation]

quiet :: Stage -> IO ()
quiet _ = return ()

fixture :: (FilePath -> FilePath -> IO a) -> IO a
fixture action = withSandbox $ \box -> do
  let r = scanRoot box </> "repo"
      f = home box </> "tags.shi"
  createDirectory r
  action r f

refused :: Result -> Assertion
refused (NotSaved s) = assertBool "missing cause" (not (null s))
refused other = assertFailure ("expected refusal, got " ++ show other)

labels :: FilePath -> FilePath -> IO (Either String [String])
labels f r = do
  roots <- scan [r]
  view <- load f roots
  return (view M.! r)

separation :: TestTree
separation = testGroup "settings separation"
  [ testCase "edits check both the source and destination through replacement" $ do
      forM_ [Locked,ReadInput,Staged,Published] $ \stop -> fixture $ \r f -> do
        roots <- scan [r]
        edit quiet f roots [r] (AddTag "keep") >>= (@?= Saved [])
        old <- B.readFile f
        let config = takeDirectory f </> "config.toml"
            redirect stage = when (stage == stop) (createSymbolicLink f config)
        (result,view) <- editView redirect f roots [r] (AddTag "fresh")
        readSymbolicLink config >>= (@?= f)
        if stop == Published then do
          result @?= Saved []
          case view of
            Just (_,rows) -> unavailable (rows M.! r)
            Nothing -> assertFailure "no committed view"
        else collision result >> B.readFile f >>= (@?= old)
        labels f r >>= unavailable
        removeLink config
        labels f r >>= (@?= Right ("keep" : ["fresh" | stop == Published]))
  , testCase "review, adoption and backup stop on a newly shared file" $ do
      forM_ [Locked,ReadInput,Closed "original",BackupReady,Staged] $ \stop -> fixture $ \r f -> do
        let parent = takeDirectory f
            config = parent </> "config.toml"
            original = "repo/keep\n"
            redirect stage = do
              let phase = case stage of
                    Closed temp -> Closed (takeFileName temp)
                    _ -> stage
              when (phase == stop) (createSymbolicLink f config)
        rules <- X.validate [r ++ "-excluded"]
        roots <- scanWith rules [r]
        B.writeFile f original
        consent <- review f roots r >>= either assertFailure return
        (answer,view) <- adoptView redirect f roots consent
        collision answer
        case view of
          Just (_,rows) -> unavailable (rows M.! r)
          Nothing -> assertFailure "no fresh view after refusal"
        review f roots r >>= unavailable
        B.readFile config >>= (@?= original)
        readSymbolicLink config >>= (@?= f)
        entries <- listDirectory parent
        let copies = filter ("tags.shi.backup-" `isPrefixOf`) entries
        assertBool (show entries) (not (any (".tags-" `isPrefixOf`) entries))
        mapM (B.readFile . (parent </>)) copies >>= (@?= [original | stop `elem` [BackupReady,Staged]])
        removeLink config
        adopt quiet f roots consent >>= (@?= Saved [])
        labels f r >>= (@?= Right ["keep"])
  , testCase "a moved source cannot become configuration during a migration" $ fixture $ \r f -> do
      let config = takeDirectory f </> "config.toml"
          redirect ReadInput = renameFile f config >> B.writeFile f "other/changed\n"
          redirect _ = return ()
      roots <- scan [r]
      B.writeFile f "other/keep\n"
      edit redirect f roots [r] (AddTag "never") >>= collision
      B.readFile f >>= (@?= "other/changed\n")
      B.readFile config >>= (@?= "other/keep\n")
      filter ("tags.shi.backup-" `isPrefixOf`) <$> listDirectory (takeDirectory f) >>= (@?= [])
  , testCase "redirecting the logical tag path cannot publish to its old target" $ do
      forM_ [Locked,Staged] $ \stop -> fixture $ \r f -> do
        let config = takeDirectory f </> "config.toml"
            actual = f ++ "-other"
            redirect stage = when (stage == stop) (removeLink f >> createSymbolicLink config f)
        B.writeFile config ""
        B.writeFile actual ""
        createSymbolicLink actual f
        roots <- scan [r]
        edit redirect f roots [r] (AddTag "never") >>= refused
        readSymbolicLink f >>= (@?= config)
        labels f r >>= unavailable
        mapM_ (\path -> B.readFile path >>= (@?= "")) [actual,config]
  , testCase "dangling settings cannot become a first tag file" $ fixture $ \r f -> do
      let config = takeDirectory f </> "config.toml"
      roots <- scan [r]
      createSymbolicLink f config
      labels f r >>= unavailable
      edit quiet f roots [r] (AddTag "never") >>= collision
      doesPathExist f >>= (@?= False)
      readSymbolicLink config >>= (@?= f)
  , testCase "the last ownership recheck can still reveal a collision" $ fixture $ \_ f -> do
      let config = takeDirectory f </> "config.toml"
      B.writeFile f ""
      transact Nothing quiet f (\_ -> return (Just (Change "new/tag\n" False (createSymbolicLink f config)))) >>= collision
      B.readFile config >>= (@?= "")
  ]
  where
    reason why = assertBool why ("config.toml" `isInfixOf` why)
    unavailable (Left why) = reason why
    unavailable (Right _) = assertFailure "shared store was used"
    collision (NotSaved why) = reason why
    collision other = assertFailure ("expected refusal, got " ++ show other)

inputs :: TestTree
inputs = testGroup "input"
  [ testCase "absent is read without making the parent, including an empty edit" $ fixture $ \r f -> do
      let dest = f </> "nested" </> "tags.shi"
      labels dest r >>= (@?= Right [])
      roots <- scan [r]
      edit quiet dest roots [] (AddTag "never") >>= (@?= Unchanged)
      doesPathExist f >>= (@?= False)
      edit quiet dest roots [r] (AddTag "") >>= (@?= Saved [])
      labels dest r >>= (@?= Right [""])
      s <- getFileStatus dest
      fileMode s .&. 0o777 @?= 0o600
  , testCase "an intermediate regular file is an error" $ fixture $ \r f -> do
      B.writeFile f "not a directory"
      let dest = f </> "tags.shi"
      labels dest r >>= either (const (return ())) (const (assertFailure "not absent"))
      roots <- scan [r]
      edit quiet dest roots [r] (AddTag "oops") >>= refused
      B.readFile f >>= (@?= "not a directory")
  , testCase "bad records prevent a write even beside valid outside labels" $ fixture $ \r f -> do
      roots <- scan [r]
      forM_ ["(\"/r\",[\"cut\n","bad\n","a/x\na/x\n","a/\255\n","a/unterminated","(\"/x\",[])\n(\"/x\",[])\n"] $ \bad -> do
        let input = "outside/save\n" <> bad
        B.writeFile f input
        labels f r >>= either (const (return ())) (const (assertFailure "not unavailable"))
        edit quiet f roots [r] (AddTag "x") >>= refused
        B.readFile f >>= (@?= input)
  , testCase "wrong types, dangling and looping links never become stores" $ fixture $ \r f -> do
      roots <- scan [r]
      forM_ [createDirectory f, createNamedPipe f 0o600, createSymbolicLink (f ++ "-missing") f,
             createSymbolicLink f f] $ \make -> do
        make
        labels f r >>= either (const (return ())) (const (assertFailure "wrong type"))
        edit quiet f roots [r] ClearTags >>= refused
        s <- getSymbolicLinkStatus f
        if isDirectory s then removeDirectory f else removeLink f
  ]

ownership :: TestTree
ownership = testGroup "owners"
  [ testCase "aliases bind once, do not move on retarget, and recognize a replacement" $ fixture $ \r f -> do
      let alt = r ++ "-link"
          other = r ++ "-other"
      createDirectory other
      createSymbolicLink r alt
      roots <- scan [r,alt]
      edit quiet f roots [r,alt] (AddTag "a|b") >>= (@?= Saved [])
      labels f r >>= (@?= Right ["a|b"])
      labels f alt >>= (@?= Right ["a|b"])
      removeLink alt
      createSymbolicLink other alt
      labels f alt >>= (@?= Right [])
      edit quiet f roots [r,alt] (AddTag "no") >>= refused
      labels f r >>= (@?= Right ["a|b"])
      renameDirectory r (r ++ "-old")
      createDirectory r
      labels f r >>= either (const (return ())) (const (assertFailure "replacement"))
      removeDirectory r
      renameDirectory (r ++ "-old") r
      labels f r >>= (@?= Right ["a|b"])
  , testCase "pending through unrelated conversion, stale and fresh consent, exact backups" $ fixture $ \r f -> do
      let other = r ++ "-other"
          input = C.pack (show (r,["red","red",""]::[String]) ++ "\nmissing/keep\n")
      createDirectory other
      B.writeFile f input
      roots <- scan [r,other]
      old <- review f roots r >>= either assertFailure return
      edit quiet f roots [r] ClearTags >>= refused
      B.readFile f >>= (@?= input)
      edit quiet f roots [other] (AddTag "B") >>= (@?= Saved [])
      converted <- B.readFile f
      adopt quiet f roots old >>= refused
      B.readFile f >>= (@?= converted)
      fresh <- review f roots r >>= either assertFailure return
      adopt quiet f roots fresh >>= (@?= Saved [])
      labels f r >>= (@?= Right ["red","red",""])
      labels f other >>= (@?= Right ["B"])
      entries <- listDirectory (takeDirectory f)
      let copies = filter ("tags.shi.backup-" `isPrefixOf`) entries
      length copies @?= 2
      contents <- mapM (B.readFile . (takeDirectory f </>)) copies
      assertBool "conversion and adoption backups" (input `elem` contents && converted `elem` contents)
      saved <- B.readFile f >>= either assertFailure return . decodeStore
      assertBool "outside source lost" (Pending Slash "missing" ["keep"] `elem` records saved)
  , testCase "differing lists block, identical lists require consent, lone empty permits first add" $ fixture $ \r f -> do
      let link = r ++ "-link"
          line p vs = C.pack (show (p,vs :: [String]) ++ "\n")
      createSymbolicLink r link
      roots <- scan [link]
      forM_ [[],["x"],["", "x"]] $ \vs -> do
        let old = line r ["x",""] <> line link vs
        B.writeFile f old
        review f roots link >>= either (const (return ())) (const (assertFailure "conflict"))
        edit quiet f roots [link] (AddTag "test") >>= refused
        B.readFile f >>= (@?= old)
      B.writeFile f (line r ["x"] <> line link ["x"])
      consent <- review f roots link >>= either assertFailure return
      adopt quiet f roots consent >>= (@?= Saved [])
      labels f r >>= (@?= Right ["x"])
      B.writeFile f (line r [])
      edit quiet f roots [link] (AddTag "first") >>= (@?= Saved [])
      labels f r >>= (@?= Right ["first"])
  , testCase "legacy case variants require physical agreement" $ fixture $ \r f -> do
      let upper = takeDirectory r </> "REPO"
      B.writeFile f "REPO/archive\n"
      same <- doesDirectoryExist upper
      view <- labels f r
      if same then case view of
        Left why -> assertBool why ("review" `isInfixOf` why)
        Right xs -> assertFailure ("unconfirmed old labels looked known: " ++ show xs)
      else view @?= Right []
  , testCase "a second plausible owner cannot disappear when a link changes during review" $ fixture $ \r f -> do
      let other = takeDirectory r </> "elsewhere" </> "repo"
      createDirectoryIfMissing True other
      B.writeFile f "repo/red\n"
      roots <- scan [r,other]
      let conflict = review f roots r >>= either (const (return ())) (const (assertFailure "owner vanished"))
      conflict
      renameDirectory other (other ++ "-away")
      createSymbolicLink r other
      conflict
      B.readFile f >>= (@?= "repo/red\n")
  , testCase "missing birth evidence is distinct from a new or empty store" $ fixture $ \r f -> do
      let noProof = Scan X.none S.empty (M.singleton r (Left "birth unavailable")) mempty mempty
      load f noProof >>= (@?= M.singleton r (Left "birth unavailable"))
      edit quiet f noProof [r] (AddTag "x") >>= refused
      doesPathExist f >>= (@?= False)
      roots <- scan [r]
      edit quiet f roots [r] (AddTag "x") >>= (@?= Saved [])
      before <- B.readFile f
      edit quiet f noProof [r] ClearTags >>= refused
      B.readFile f >>= (@?= before)
  , testCase "the complete store establishes ambiguity across scan subsets" $ fixture $ \r f -> do
      let other = takeDirectory r </> "elsewhere" </> "repo"
          old = C.pack ("repo/red\n" ++ show (other,[]::[String]) ++ "\n")
      B.writeFile f old
      roots <- scan [r]
      forM_ [False,True] $ \available -> do
        when available (createDirectoryIfMissing True other)
        review f roots r >>= either (const (return ())) (const (assertFailure "owner guessed"))
        edit quiet f roots [r] ClearTags >>= refused
        B.readFile f >>= (@?= old)
  , testCase "an alias appearing after review requires fresh consent" $ fixture $ \r f -> do
      let other = r ++ "-alias"
          old = C.pack (unlines [show (p,["red"]::[String]) | p <- [r,other]])
      B.writeFile f old
      roots <- scan [r]
      question <- review f roots r >>= either assertFailure return
      createSymbolicLink r other
      adopt quiet f roots question >>= refused
      B.readFile f >>= (@?= old)
      question' <- review f roots r >>= either assertFailure return
      adopt quiet f roots question' >>= (@?= Saved [])
      labels f other >>= (@?= Right ["red"])
  , testCase "directory evidence distinguishes a recycled inode or a changed device" $ fixture $ \r f -> do
      roots <- scan [r]
      edit quiet f roots [r] (AddTag "old") >>= (@?= Saved [])
      store <- B.readFile f >>= either assertFailure return . decodeStore
      case records store of
        [Bound p (Stamp dev ino born nanos) tags] ->
          forM_ [Stamp dev ino (born-1) nanos, Stamp (dev+1) ino born nanos] $ \stamp -> do
            bytes <- either assertFailure return (encodeStore [Bound p stamp tags])
            B.writeFile f bytes
            labels f r >>= either (const (return ())) (const (assertFailure "old binding reused"))
            edit quiet f roots [r] (AddTag "new") >>= refused
            B.readFile f >>= (@?= bytes)
        _ -> assertFailure "missing bound record"
  , testCase "old aliases that split, disappear and return remain uncertain until a fresh match" $ fixture $ \r f -> do
      let alias = takeDirectory r </> "sub" </> "repo"
          old = "repo/archive\n"
      createDirectory (takeDirectory alias)
      createSymbolicLink r alias
      roots <- scan [r,alias]
      B.writeFile f old
      consent <- review f roots r >>= either assertFailure return
      let conflict = do
            result <- review f roots r
            case result of
              Left why -> assertBool why ("possible owner" `isInfixOf` why)
              Right _ -> assertFailure "did not retain competing owner"
            edit quiet f roots [r] ClearTags >>= refused
            adopt quiet f roots consent >>= refused
            B.readFile f >>= (@?= old)
      removeLink alias
      conflict
      createDirectory alias
      conflict
      removeDirectory alias
      createSymbolicLink r alias
      fresh <- review f roots r >>= either assertFailure return
      adopt quiet f roots fresh >>= (@?= Saved [])
      labels f r >>= (@?= Right ["archive"])
  , testCase "late appearing alias before publication blocks adoption" $ fixture $ \r f -> do
      let alias = r ++ "-link"
          old = C.pack (unlines [show (p,["red"]::[String]) | p <- [r,alias]])
          change Staged = createSymbolicLink r alias
          change _ = return ()
      B.writeFile f old
      roots <- scan [r]
      consent <- review f roots r >>= either assertFailure return
      result <- adopt change f roots consent
      case result of
        NotSaved why -> assertBool why ("changed" `isInfixOf` why)
        _ -> assertFailure "accepted stale consent"
      B.readFile f >>= (@?= old)
  , testCase "a verified label does not follow a lexical parent through a link" $ fixture $ \r f -> do
      let parent = takeDirectory r
          sibling = parent </> "other"
          alias = parent </> "alias"
          spelling = alias </> ".." </> "repo"
      createDirectoryIfMissing True (sibling </> "child")
      createDirectory (sibling </> "repo")
      createSymbolicLink (sibling </> "child") alias
      roots <- scan [r,spelling]
      edit quiet f roots [spelling] (AddTag "remote") >>= (@?= Saved [])
      labels f (sibling </> "repo") >>= (@?= Right ["remote"])
      labels f r >>= (@?= Right [])
      labels f (sibling </> "." </> "repo/") >>= (@?= Right ["remote"])
  , testCase "normalization variants require verification on this volume" $ fixture $ \r f -> do
      let dir = takeDirectory r </> "e\x301"
          alt = takeDirectory r </> "é"
      createDirectory dir
      B.writeFile f (C.pack (show ("é" :: String,["old"] :: [String]) ++ "\n"))
      roots <- scan [dir,r]
      same <- doesDirectoryExist alt
      answer <- review f roots dir
      case answer of
        Left why -> assertBool why (not same)
        Right consent -> do
          assertBool "not the same directory" same
          adopt quiet f roots consent >>= (@?= Saved [])
          labels f dir >>= (@?= Right ["old"])
      labels f r >>= (@?= Right [])
  , testCase "linked worktrees and unrelated clones with the same name stay independent" $ withSandbox $ \box -> do
      repo <- newRepo box "same"
      let dir = repoPath repo
          link = scanRoot box </> "linked" </> "same"
          other = scanRoot box </> "second" </> "same"
          file = home box </> "tags.shi"
      mapM_ (createDirectory . takeDirectory) [link,other]
      _ <- fixtureGit box dir ["worktree", "add", "--detach", link, "HEAD"]
      _ <- fixtureGit box dir ["clone", "-q", dir, other]
      roots <- scan [dir,link,other]
      edit quiet file roots [link] (AddTag "linked") >>= (@?= Saved [])
      edit quiet file roots [other] (AddTag "other") >>= (@?= Saved [])
      load file roots >>= (@?= M.fromList [(dir, Right []),(link,Right ["linked"]),(other,Right ["other"])])
  , testCaseInfo "outside absolute and basename records survive a many-record edit" $ fixture $ \r f -> do
      let paths = [takeDirectory r </> ("missing-" ++ show n) | n <- [1..500::Int]]
          original = C.pack (unlines ([show (p,["outside"]::[String]) | p <- paths]
                         ++ ["legacy-" ++ show n ++ "/red" | n <- [1..500::Int]]))
      B.writeFile f original
      roots <- scan [r]
      start <- getMonotonicTime
      edit quiet f roots [r] (AddTag "new") >>= (@?= Saved [])
      end <- getMonotonicTime
      result <- B.readFile f >>= either assertFailure return . decodeStore
      old <- either assertFailure return (decodeStore original)
      take 1000 (records result) @?= records old
      labels f r >>= (@?= Right ["new"])
      return (show (B.length original) ++ " bytes, 500 absolute and 500 basename records, " ++ show (end-start) ++ " s")
  , testGroup "old names"
      [ testCase "folded ambiguity is not lost before the first review" $ folded "repo" "REPO"
      , testCase "normalization ambiguity is not lost after a rename" $ folded "é" "e\x301"
      , testCase "a distinct sibling file, directory or broken link does not own this directory" $ fixture $ \r f -> do
          let sibling = takeDirectory r </> "é"
              unrelated = C.pack (show ("é"::String,["old"]::[String]) ++ "\n")
          roots <- scan [r]
          forM_ [(B.writeFile sibling "file",removeFile sibling),
                 (createSymbolicLink "never-present" sibling, removeLink sibling),
                 (createDirectory sibling,removeDirectory sibling)] $ \(make,clean) ->
            bracket_ make clean $ do
              B.writeFile f unrelated
              labels f r >>= (@?= Right [])
              edit quiet f roots [r] (AddTag "local") >>= (@?= Saved [])
              labels f r >>= (@?= Right ["local"])
              edit quiet f roots [r] ClearTags >>= (@?= Saved [])
              store <- B.readFile f >>= either assertFailure return . decodeStore
              assertBool "unrelated source lost" (Pending Tuple "é" ["old"] `elem` records store)
      , testCase "folding in one parent cannot grant labels in another" $ do
          let one = S.singleton (Just (Stamp 1 1 1 1))
              two = S.singleton (Just (Stamp 2 1 1 1))
              key = S.singleton "REPO"
              a = (M.singleton "repo" one, M.fromList [("repo",(1,1)),("REPO",(1,1))], S.empty)
              distinct = (M.singleton "repo" two, M.fromList [("repo",(2,1)),("REPO",(2,2))], S.empty)
              absent = (M.singleton "repo" two, M.singleton "repo" (2,1), S.empty)
              unknown = (M.singleton "repo" two, M.empty, S.empty)
          Names.combine key [a,distinct] @?= M.singleton "REPO" one
          Names.combine key [absent,a] @?= M.singleton "REPO" one
          Names.combine key [unknown,a] @?= M.singleton "REPO" (S.insert Nothing one)
          Names.combine key [distinct,absent] @?= M.empty
      , testCase "a separate link to the same target is not an alternate case spelling" $ fixture $ \r f -> do
          let other = takeDirectory r </> "unrelated-é"
          createSymbolicLink r other
          B.writeFile f (C.pack (show ("unrelated-é"::String,["old"]::[String]) ++ "\n"))
          labels f r >>= (@?= Right [])
      , testCase "a pending absolute path cannot change its destination after deferral" $ fixture $ \r f -> do
          let alias = r ++ "-legacy"
              other = r ++ "-other"
              old = C.pack (show (alias,["red"]::[String]) ++ "\n")
          createDirectory other
          createSymbolicLink r alias
          B.writeFile f old
          initial <- scan [other,r]
          (frozen,_) <- initialView f initial
          removeLink alias
          createSymbolicLink other alias
          forM_ [other,r] $ \p -> do
            review f frozen p >>= either (const (return ())) (const (assertFailure "owner transferred"))
            edit quiet f frozen [p] (AddTag "no") >>= refused
            B.readFile f >>= (@?= old)
          fresh <- scan [other,r]
          consent <- review f fresh other >>= either assertFailure return
          adopt quiet f fresh consent >>= (@?= Saved [])
          labels f other >>= (@?= Right ["red"])
          labels f r >>= (@?= Right [])
      , testCaseInfo "many non-ASCII names in one parent" $ fixture $ \r f -> do
          let paths = [takeDirectory r </> ("path-é-" ++ show n) | n <- [1..100::Int]]
              raw = C.pack (unlines [show ("other-ä-" ++ show n,["x"]::[String]) | n <- [1..200::Int]])
          mapM_ createDirectory paths
          B.writeFile f raw
          roots <- scan paths
          start <- getMonotonicTime
          observed <- load f roots
          observed @?= M.fromList [(p,Right []) | p <- paths]
          edit quiet f roots (take 1 paths) (AddTag "new") >>= (@?= Saved [])
          finish <- getMonotonicTime
          return ("100 directories, 200 non-ASCII names, load and edit in " ++ show (finish - start) ++ " s")
      ]
  ]

folded :: FilePath -> FilePath -> Assertion
folded name variant = fixture $ \r f -> do
  let a = takeDirectory r </> "A" </> name
      b = takeDirectory r </> "B" </> name
      alt p = takeDirectory p </> variant
      off = b ++ "-away"
      source vs = C.pack (show (variant,vs::[String]) ++ "\n")
  mapM_ (createDirectoryIfMissing True) [a,b]
  roots <- scan [a,b]
  same <- doesDirectoryExist (alt a)
  B.writeFile f (source ["archive"])
  if not same then do
    labels f a >>= (@?= Right [])
    createDirectory (alt a)
    labels f a >>= (@?= Right [])
    labels f (alt a) >>= either (const (return ())) (const (assertFailure "not pending"))
  else do
    let blocked state old = do
          question <- review f state a
          case question of
            Left why -> assertBool why ("possible owner" `isInfixOf` why)
            Right _ -> assertFailure "unsafe adoption"
          edit quiet f state [a] (AddTag "no") >>= refused
          B.readFile f >>= (@?= old)
    renameDirectory b off
    blocked roots (source ["archive"])
    B.writeFile f (source [])
    blocked roots (source [])
    renameDirectory off b
    B.writeFile f (source ["archive"])
    (frozen,_) <- initialView f roots
    blocked frozen (source ["archive"])
    renameDirectory b off
    blocked frozen (source ["archive"])
    reopened <- scan [a]
    consent <- review f reopened a >>= either assertFailure return
    adopt quiet f reopened consent >>= (@?= Saved [])
    labels f a >>= (@?= Right ["archive"])

publication :: TestTree
publication = testGroup "publication"
  [ testCase "mode, owner, link and unchanged remove" $ fixture $ \r f -> do
      let link = f ++ "-link"
      B.writeFile f ""
      setFileMode f 0o640
      createSymbolicLink f link
      before <- getFileStatus f
      roots <- scan [r]
      edit quiet link roots [r] (AddTag "x") >>= (@?= Saved [])
      isSymbolicLink <$> getSymbolicLinkStatus link >>= (@?= True)
      after <- getFileStatus f
      (fileOwner after,fileGroup after,fileMode after) @?= (fileOwner before,fileGroup before,fileMode before)
      assertBool "in-place write" (fileID before /= fileID after)
      edit quiet f roots [r] (RemoveTag "y") >>= (@?= Unchanged)
      fileID <$> getFileStatus f >>= (@?= fileID after)
      createLink f (f ++ "-other")
      edit quiet f roots [r] ClearTags >>= refused
      removeLink (f ++ "-other")
      bracket_ (setFileMode f 0o444) (setFileMode f 0o600) $ do
        labels f r >>= (@?= Right ["x"])
        edit quiet f roots [r] ClearTags >>= refused
  , testCase "short, extra or incomplete reads fail at the open descriptor" $ fixture $ \_ f -> do
      B.writeFile f "a/x\nb/y\n"
      let readAt n = bracket (openInput f) closeFd (`readExactly` n)
          rejected n message = do
            result <- try (readAt n)
            case result of
              Left why -> assertBool (show why) (message `isInfixOf` show (why :: IOException))
              Right bytes -> assertFailure ("length mismatch accepted: " ++ show bytes)
      readAt 8 >>= (@?= "a/x\nb/y\n")
      rejected 4 "extra data"
      rejected 10 "incomplete"
      rejected 0 "extra data"
      rejected (-1) "too large"
      B.writeFile f ("\n" <> B.replicate 131072 97)
      rejected 131073 "final LF"
      B.writeFile f (B.replicate 65535 97 <> "\n\n")
      rejected 65537 "empty line"
  , testCase "every operation from read through cleanup is inside one lock" $ fixture $ \r f -> do
      roots <- scan [r]
      let available = bracket (openDirectory (takeDirectory f)) closeFd tryLock
      available >>= (@?= True)
      seen <- newIORef []
      B.writeFile f "other/keep\n"
      let check stage = do
            available >>= (@?= False)
            modifyIORef' seen (++ [stage])
      edit check f roots [r] (AddTag "x") >>= (@?= Saved [])
      observations <- readIORef seen
      [stage | stage <- observations, stage `elem` [Locked, ReadInput, BackupReady, Staged, Published]]
        @?= [Locked, ReadInput, BackupReady, Staged, Published]
      length [() | Cleaning _ <- observations] @?= 1
      available >>= (@?= True)
  , testCase "no writer on a read-only parent, even for first creation" $ fixture $ \r f -> do
      roots <- scan [r]
      let parent = takeDirectory f
          protect = bracket_ (setFileMode parent 0o500) (setFileMode parent 0o700)
      protect (edit quiet f roots [r] (AddTag "x") >>= refused)
      doesPathExist f >>= (@?= False)
      edit quiet f roots [r] (AddTag "x") >>= (@?= Saved [])
      before <- B.readFile f
      protect (edit quiet f roots [r] ClearTags >>= refused)
      B.readFile f >>= (@?= before)
  , testCase "a real failed rename preserves the original and clears the private stage" $ fixture $ \r f -> do
      roots <- scan [r]
      edit quiet f roots [r] (AddTag "x") >>= (@?= Saved [])
      before <- B.readFile f
      let parent = takeDirectory f
          protect Staged = setFileMode parent 0o500
          protect (Cleaning _) = setFileMode parent 0o700
          protect _ = return ()
      edit protect f roots [r] ClearTags `finally` setFileMode parent 0o700 >>= refused
      B.readFile f >>= (@?= before)
      listDirectory parent >>= (@?= ["tags.shi"])
      edit quiet f roots [r] ClearTags >>= (@?= Saved [])
  , testCase "failed cleanup after rename reports commitment and leaves other files alone" $ fixture $ \r f -> do
      roots <- scan [r]
      let leave (Cleaning dir) = B.writeFile (dir </> "unowned") "sentinel"
          leave _ = return ()
      result <- edit leave f roots [r] (AddTag "done")
      case result of
        Saved (why:_) -> assertBool "missing cleanup cause" (not (null why))
        _ -> assertFailure (show result)
      labels f r >>= (@?= Right ["done"])
      children <- filter (".tags-" `isPrefixOf`) <$> listDirectory (takeDirectory f)
      length children @?= 1
      edit quiet f roots [r] (AddTag "again") >>= (@?= Saved [])
      forM_ children $ \dir -> B.readFile (takeDirectory f </> dir </> "unowned") >>= (@?= "sentinel")
  , testCase "backup collision never replaces an earlier recovery file" $ fixture $ \r f -> do
      B.writeFile f "outside/keep\n"
      roots <- scan [r]
      let collide (Closed path) | takeFileName path == "original" =
            B.writeFile (takeDirectory f </> ("tags.shi.backup-" ++ takeFileName (takeDirectory path))) "older"
          collide _ = return ()
          copies = filter ("tags.shi.backup-" `isPrefixOf`) <$> listDirectory (takeDirectory f)
      edit collide f roots [r] (AddTag "x") >>= refused
      B.readFile f >>= (@?= "outside/keep\n")
      names <- copies
      length names @?= 1
      edit quiet f roots [r] (AddTag "x") >>= (@?= Saved [])
      length <$> copies >>= (@?= 2)
      forM_ names $ \p -> B.readFile (takeDirectory f </> p) >>= (@?= "older")
  , testCase "cancellation releases descriptors and cleans only this attempt" $ fixture $ \r f -> do
      roots <- scan [r]
      forM_ [Locked,ReadInput,Staged,Published] $ \stop -> do
        let hit stage = when (stage == stop) (throwIO ThreadKilled)
        result <- try (edit hit f roots [r] (AddTag "x"))
        result @?= Left ThreadKilled
        if stop == Published then labels f r >>= (@?= Right ["x"])
          else doesPathExist f >>= (@?= False)
        bracket (openDirectory (takeDirectory f)) closeFd tryLock >>= (@?= True)
        filter (".tags-" `isPrefixOf`) <$> listDirectory (takeDirectory f) >>= (@?= [])
      edit quiet f roots [r] ClearTags >>= (@?= Saved [])
  , testGroup "controlled faults"
      [ testCase (name ++ " " ++ operation) $ fixture $ \r f -> do
          roots <- scan [r]
          let original = "outside/untouched\n"
              hit stage = when (stage == at name) (fail ("injected " ++ operation))
              at' stage = case stage of
                Created path -> Created (takeFileName path)
                Partial path -> Partial (takeFileName path)
                Syncing path -> Syncing (takeFileName path)
                Closed path -> Closed (takeFileName path)
                other -> other
          B.writeFile f original
          result <- edit (hit . at') f roots [r] (AddTag "x")
          case result of
            NotSaved why | ("injected " ++ operation) `isInfixOf` why -> return ()
            _ -> assertFailure ("missing fault: " ++ show result)
          B.readFile f >>= (@?= original)
          entries <- listDirectory (takeDirectory f)
          filter (".tags-" `isPrefixOf`) entries @?= []
          let copies = filter ("tags.shi.backup-" `isPrefixOf`) entries
          length copies @?= if name == "original" then 0 else 1
          forM_ copies $ \p -> B.readFile (takeDirectory f </> p) >>= (@?= original)
          edit quiet f roots [r] (AddTag "x") >>= (@?= Saved [])
      | name <- ["candidate","original"]
      , (operation,at) <- [("creation",Created),("partial write",Partial),("fsync",Syncing),("late close",Closed)] ]
  , testGroup "operation results" $
      testCase "successful sync and close for each file" (operationResult Nothing) :
      [testCase (name ++ " reports " ++ op ++ " failure") (operationResult (Just (name,op)))
      | name <- ["original","candidate"], op <- ["sync","close"]]
  ]

-- Model an error returned by an operation after the OS has consumed the
-- bytes or descriptor. Record disposal even on sync failure. A second
-- close is a test failure before it can touch a recycled descriptor.
operationResult :: Maybe (FilePath,String) -> Assertion
operationResult fault = fixture $ \r file -> do
  let old = "outside/keep\n"
      parent = takeDirectory file
  B.writeFile file old
  before <- getFileStatus file
  identity <- fingerprint r
  let proposed = [Pending Slash "outside" ["keep"], Bound r identity ["new"]]
  bytes <- either assertFailure return (encodeStore proposed)
  events <- newIORef []
  stages <- newIORef []
  let operate op real name fd = do
        let key = (name,op)
        seen <- readIORef events
        when (key `elem` seen) (assertFailure ("duplicate operation " ++ show key))
        modifyIORef' events (++ [key])
        () <- real fd
        when (Just key == fault) (fail ("late failure of " ++ show key))
      ops = CopyOps (operate "sync" syncFile) (operate "close" closeFd)
      record stage = modifyIORef' stages (++ [stage])
      prepare raw = do
        raw @?= Just old
        let check = when (fault /= Nothing) $
              assertFailure "publication attempted after injected operation failure"
        return (Just (Change bytes True check))
      both name = [(name,"sync"),(name,"close")]
      reachedCandidate = fmap fst fault /= Just "original"
  answer <- transactWith ops Nothing record file prepare
  readIORef events >>= (@?= both "original" ++ [op | reachedCandidate, op <- both "candidate"])
  points <- readIORef stages
  length (filter (== Published) points) @?= if fault == Nothing then 1 else 0
  length (filter (== BackupReady) points) @?= if reachedCandidate then 1 else 0
  case fault of
    Nothing -> do
      answer @?= Saved []
      B.readFile file >>= (@?= bytes)
    Just failed -> do
      case answer of
        NotSaved why -> assertBool why (("late failure of " ++ show failed) `isInfixOf` why)
        _ -> assertFailure ("operation failure lost: " ++ show answer)
      fileID <$> getFileStatus file >>= (@?= fileID before)
      B.readFile file >>= (@?= old)
  bracket (openDirectory parent) closeFd tryLock >>= (@?= True)
  children <- listDirectory parent
  filter (".tags-" `isPrefixOf`) children @?= []
  let backups = filter ("tags.shi.backup-" `isPrefixOf`) children
  length backups @?= if reachedCandidate then 1 else 0
  forM_ backups $ \p -> B.readFile (parent </> p) >>= (@?= old)
  roots <- scan [r]
  edit quiet file roots [r] (AddTag "retry") >>= (@?= Saved [])
  labels file r >>= (@?= Right (["new" | fault == Nothing] ++ ["retry"]))
  forM_ backups $ \p -> B.readFile (parent </> p) >>= (@?= old)
