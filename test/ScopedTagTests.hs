{-# LANGUAGE OverloadedStrings #-}

module ScopedTagTests (scopedTagTests) where

import Control.Monad (forM_)
import qualified Data.ByteString as B
import Data.List (isPrefixOf)
import qualified Data.ByteString.Char8 as C
import qualified Data.Map.Strict as M
import Dashboard (TagEdit(..))
import qualified Exclusions
import Sandbox (home, scanRoot, withSandbox)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, listDirectory, renameDirectory)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (createSymbolicLink, readSymbolicLink, removeLink)
import qualified Taggy
import Tags.Format (Origin(..), Record(..), Store(..), decodeStore, encodeStore)
import Tags.Native (fingerprint)
import Tags.Store (Result(..), Stage(..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

quiet :: Stage -> IO ()
quiet _ = return ()

denied :: Either String a -> Assertion
denied (Left why) = assertBool "missing refusal reason" (not (null why))
denied (Right _) = assertFailure "accepted an uncertain tag owner"

refused :: Result -> Assertion
refused (NotSaved why) = denied (Left why)
refused result = assertFailure ("expected refusal, got " ++ show result)

checkRecords :: FilePath -> [Record] -> Assertion
checkRecords path expected = do
  bytes <- B.readFile path
  decodeStore bytes @?= Right (Store False expected)

-- A populated pending list needs a review. A lone empty one allows the
-- first edit directly, so checking the review alone would miss data loss.
blocked :: FilePath -> Taggy.Scan -> FilePath -> Assertion
blocked file roots path = do
  before <- B.readFile file
  ((observed,view),answer) <- Taggy.reviewView file roots path
  denied (view M.! path)
  denied answer
  Taggy.edit quiet file observed [path] (AddTag "never") >>= refused
  B.readFile file >>= (@?= before)

scopedTagTests :: TestTree
scopedTagTests = testGroup "scoped tags"
  [ testCase "a competitor only at initial resolution survives the final recheck" (transient First)
  , testCase "a competitor only during recheck survives successful reprojection" (transient Last)
  , testCase "a competitor only during recheck survives the failed save reread" (transient FailedSave)
  , testCase "a saved alias into an excluded tree blocks replacing an empty legacy list" (savedAlias True)
  , testCase "a saved alias into an excluded tree blocks a legacy offer" (savedAlias False)
  , testCase "a saved alias changed before consent or recheck stays a competitor" changedAlias
  , testCase "a redirected rule preserves alternate competitor spellings through reprojection" redirectedRule
  , testCase "overlapping rules keep the named descendant as a possible owner" $
      withSandbox $ \box -> do
        let visible = scanRoot box </> "repo"
            parent = scanRoot box </> "hidden"
            other = parent </> "repo"
            file = home box </> "tags.shi"
        createDirectory visible
        createDirectoryIfMissing True other
        rules <- Exclusions.validate [parent,other,parent]
        roots <- Taggy.scanWith rules [visible]
        forM_ ["repo/\n","repo/old\n"] $ \old -> do
          B.writeFile file old
          (observed,view) <- Taggy.initialView file roots
          M.keys view @?= [visible]
          denied (view M.! visible)
          blocked file observed visible
          B.readFile file >>= (@?= old)
        -- No stored absolute path and no competing owner in a fresh subset.
        reopened <- Taggy.scan [visible]
        consent <- Taggy.review file reopened visible >>= either assertFailure return
        Taggy.adopt quiet file reopened consent >>= (@?= Saved [])
        Taggy.load file reopened >>= (@?= M.singleton visible (Right ["old"]))
  , testCase "excluded saved owners survive an unrelated edit and review" $
      withSandbox $ \box -> do
        let root = scanRoot box
            parent = root </> "hidden"
            visible = root </> "repo"
            hidden = parent </> "repo"
            bound = parent </> "bound"
            editable = root </> "editable"
            unique = root </> "unique"
            file = home box </> "tags.shi"
        mapM_ createDirectory [parent,visible,hidden,bound,editable,unique]
        original <- fingerprint bound
        added <- fingerprint editable
        adopted <- fingerprint unique
        let preserved = [Bound bound original ["one","one",""], Pending Tuple hidden ["other"],
                         Pending Slash "repo" ["old"]]
            pending = Pending Slash "unique" ["reviewed"]
            edited = Bound editable added ["new"]
        bytes <- either assertFailure return (encodeStore (preserved ++ [pending]))
        B.writeFile file bytes
        rules <- Exclusions.validate [parent]
        roots <- Taggy.scanWith rules [visible,editable,unique]
        (observed,view) <- Taggy.initialView file roots
        M.keys view @?= [editable,visible,unique]
        view M.! editable @?= Right []
        denied (view M.! visible)
        blocked file observed visible
        B.readFile file >>= (@?= bytes)
        (result,projected) <- Taggy.editView quiet file observed [editable] (AddTag "new")
        result @?= Saved []
        (fresh,latest) <- maybe (assertFailure "no projection after edit") return projected
        latest M.! editable @?= Right ["new"]
        denied (latest M.! visible)
        checkRecords file (preserved ++ [pending,edited])
        consent <- Taggy.review file fresh unique >>= either assertFailure return
        Taggy.adopt quiet file fresh consent >>= (@?= Saved [])
        checkRecords file (preserved ++ [edited,Bound unique adopted ["reviewed"]])
        reopened <- Taggy.scan [bound,editable,unique,hidden,visible]
        now <- Taggy.load file reopened
        now M.! bound @?= Right ["one","one",""]
        now M.! editable @?= Right ["new"]
        now M.! unique @?= Right ["reviewed"]
        denied (now M.! hidden)
        denied (now M.! visible)
  , testCase "an excluded anchor still claims its original stamp" $
      withSandbox $ \box -> do
        let old = scanRoot box </> "old"
            moved = scanRoot box </> "moved"
            file = home box </> "tags.shi"
        createDirectory old
        first <- Taggy.scan [old]
        Taggy.edit quiet file first [old] (AddTag "keep") >>= (@?= Saved [])
        original <- B.readFile file
        renameDirectory old moved
        createDirectory old
        rules <- Exclusions.validate [old]
        roots <- Taggy.scanWith rules [moved]
        blocked file roots moved
        renameDirectory old (old ++ "-replacement")
        renameDirectory moved old
        reopened <- Taggy.scan [old]
        Taggy.load file reopened >>= (@?= M.singleton old (Right ["keep"]))
        B.readFile file >>= (@?= original)
  , testCase "an excluded absolute alias cannot transfer a pending record mid-scan" $
      withSandbox $ \box -> do
        let visible = scanRoot box </> "visible"
            hidden = scanRoot box </> "hidden"
            alias = scanRoot box </> "alias"
            file = home box </> "tags.shi"
        mapM_ createDirectory [visible,hidden]
        createSymbolicLink hidden alias
        original <- either assertFailure return (encodeStore [Pending Tuple alias ["old"]])
        B.writeFile file original
        rules <- Exclusions.validate [hidden]
        roots <- Taggy.scanWith rules [visible]
        (observed,view) <- Taggy.initialView file roots
        view @?= M.singleton visible (Right [])
        removeLink alias
        createSymbolicLink visible alias
        blocked file observed visible
        B.readFile file >>= (@?= original)
        reopened <- Taggy.scanWith rules [visible]
        consent <- Taggy.review file reopened visible >>= either assertFailure return
        Taggy.adopt quiet file reopened consent >>= (@?= Saved [])
        Taggy.load file reopened >>= (@?= M.singleton visible (Right ["old"]))
  , testCase "an alternate spelling cannot hide a configured competitor" $
      withSandbox $ \box -> do
        let visible = scanRoot box </> "repo"
            hidden = scanRoot box </> "other" </> "repo"
            file = home box </> "tags.shi"
        createDirectory visible
        createDirectoryIfMissing True hidden
        B.writeFile file "REPO/old\n"
        rules <- Exclusions.validate [hidden]
        roots <- Taggy.scanWith rules [visible]
        folds <- doesDirectoryExist (scanRoot box </> "REPO")
        if folds then blocked file roots visible
          else Taggy.load file roots >>= (@?= M.singleton visible (Right []))
        B.readFile file >>= (@?= "REPO/old\n")
  , testCase "redirecting the exclusion after staging vetoes an unchanged owner" $
      withSandbox $ \box -> do
        let visible = scanRoot box </> "visible"
            hidden = scanRoot box </> "hidden"
            rule = scanRoot box </> "rule"
            file = home box </> "tags.shi"
            redirect Staged = removeLink rule >> createSymbolicLink visible rule
            redirect _ = return ()
            original = "visible/old\n"
        mapM_ createDirectory [visible,hidden]
        createSymbolicLink hidden rule
        B.writeFile file original
        rules <- Exclusions.validate [rule]
        roots <- Taggy.scanWith rules [visible]
        consent <- Taggy.review file roots visible >>= either assertFailure return
        Taggy.adopt redirect file roots consent >>= refused
        readSymbolicLink rule >>= (@?= visible)
        Taggy.verify roots visible >>= denied
        B.readFile file >>= (@?= original)
        let parent = takeDirectory file
        copies <- filter ("tags.shi.backup-" `isPrefixOf`) <$> listDirectory parent
        length copies @?= 1
        forM_ copies $ \name -> B.readFile (parent </> name) >>= (@?= original)
        removeLink rule
        createSymbolicLink hidden rule
        reopened <- Taggy.scanWith rules [visible]
        fresh <- Taggy.review file reopened visible >>= either assertFailure return
        Taggy.adopt quiet file reopened fresh >>= (@?= Saved [])
        Taggy.load file reopened >>= (@?= M.singleton visible (Right ["old"]))
  ]

-- The explicitly saved name is different from both the old name and
-- the ignored parent. Its destination is a competitor in a partial scan.
savedAlias :: Bool -> Assertion
savedAlias empty = withSandbox $ \box -> do
  let root = scanRoot box
      visible = root </> "visible/project"
      hidden = root </> "hidden-tree"
      competitor = hidden </> "project"
      unrelated = root </> "safe"
      alias = root </> "saved-alias"
      file = home box </> "tags.shi"
      inherited = if empty then [] else ["inherited"]
      source = Pending Tuple alias labelsOfSource
      original = (if empty then "project/\n" else "project/inherited\n")
                 <> C.pack (show (alias,labelsOfSource) ++ "\n")
      labelsOfSource = ["belongs-elsewhere"] :: [String]
  mapM_ (createDirectoryIfMissing True) [visible,competitor,unrelated,hidden </> "elsewhere"]
  createSymbolicLink competitor alias
  rules <- Exclusions.validate [hidden]
  forM_ [Exclusions.none,rules] $ \policy -> do
    B.writeFile file original
    roots <- Taggy.scanWith policy [visible,unrelated]
    (observed,_) <- Taggy.initialView file roots
    if empty then Taggy.edit quiet file observed [visible] (AddTag "fresh") >>= refused
             else Taggy.review file observed visible >>= denied
    B.readFile file >>= (@?= original)
    (outcome,projected) <- Taggy.editView quiet file observed [unrelated] (AddTag "safe")
    outcome @?= Saved []
    stamp <- fingerprint unrelated
    checkRecords file [Pending Slash "project" inherited, source, Bound unrelated stamp ["safe"]]
    (latest,_) <- maybe (assertFailure "no updated view") return projected
    removeLink alias
    createSymbolicLink (hidden </> "elsewhere") alias
    blocked file latest visible
    removeLink alias
    createSymbolicLink competitor alias
  -- With no explicit competitor, a hidden tree alone proves nothing.
  B.writeFile file "project/inherited\n"
  roots <- Taggy.scanWith rules [visible]
  consent <- Taggy.review file roots visible >>= either assertFailure return
  Taggy.adopt quiet file roots consent >>= (@?= Saved [])

changedAlias :: Assertion
changedAlias = withSandbox $ \box -> do
  let visible = scanRoot box </> "project"
      hidden = scanRoot box </> "hidden"
      alias = scanRoot box </> "alias"
      file = home box </> "tags.shi"
      point name = createSymbolicLink (hidden </> name) alias
      redirect = removeLink alias >> point "project"
      change Staged = redirect
      change _ = return ()
  mapM_ createDirectory [visible,hidden,hidden </> "elsewhere",hidden </> "project"]
  rules <- Exclusions.validate [hidden]
  bytes <- either assertFailure return (encodeStore [Pending Slash "project" ["old"], Pending Tuple alias ["other"]])
  B.writeFile file bytes
  forM_ [True,False] $ \early -> do
    point "elsewhere"
    roots <- Taggy.scanWith rules [visible]
    ((observed,_),offer) <- Taggy.reviewView file roots visible
    consent <- either assertFailure return offer
    if early then redirect >> Taggy.adopt quiet file observed consent >>= refused
             else Taggy.adopt change file observed consent >>= refused
    B.readFile file >>= (@?= bytes)
    blocked file observed visible
    removeLink alias

redirectedRule :: Assertion
redirectedRule = withSandbox $ \box -> do
  let visible = scanRoot box </> "project"
      safe = scanRoot box </> "unrelated"
      hidden = scanRoot box </> "hidden"
      link = scanRoot box </> "rule"
      file = home box </> "tags.shi"
      point name = removeLink link >> createSymbolicLink (hidden </> name) link
  mapM_ createDirectory [visible,safe,hidden,hidden </> "elsewhere",hidden </> "project"]
  createSymbolicLink (hidden </> "elsewhere") link
  rules <- Exclusions.validate [link]
  roots <- Taggy.scanWith rules [visible,safe]
  folds <- doesDirectoryExist (scanRoot box </> "PROJECT")
  B.writeFile file (if folds then "PROJECT/old\n" else "project/old\n")
  point "project"
  (seen,_) <- Taggy.initialView file roots
  blocked file seen visible
  point "elsewhere"
  (result,next) <- Taggy.editView quiet file seen [safe] (AddTag "new")
  result @?= Saved []
  (afterEdit,_) <- maybe (assertFailure "missing reprojection") return next
  blocked file afterEdit visible

data Window = First | Last | FailedSave deriving Eq

-- Only one resolution sees the competitor. No rule, file or link still
-- shows it when the live store or the successfully saved bytes are read.
transient :: Window -> Assertion
transient window = withSandbox $ \box -> do
  let root = scanRoot box
      visible = root </> "project"
      safe = root </> "safe"
      hidden = root </> "hidden"
      alias = root </> "alias"
      file = home box </> "tags.shi"
      change name = removeLink alias >> createSymbolicLink (hidden </> name) alias
      tell ReadInput | window == First = change "project"
      tell Staged = change (if window == First then "other" else "project")
      tell Published | window == Last = change "other"
      tell (Cleaning _) | window == FailedSave = change "other"
      tell _ = return ()
      records' = [Pending Slash "project" ["old"], Pending Tuple alias ["separate"]]
  mapM_ createDirectory [visible,safe,hidden,hidden </> "project",hidden </> "other"]
  createSymbolicLink (hidden </> "other") alias
  rules <- Exclusions.validate [hidden]
  bytes <- either assertFailure return (encodeStore records')
  B.writeFile file bytes
  roots <- Taggy.scanWith rules [visible,safe]
  ((seen,_),proposal) <- Taggy.reviewView file roots visible
  consent <- either assertFailure return proposal
  (result,next) <- if window == FailedSave
    then Taggy.adoptView tell file seen consent
    else Taggy.editView tell file seen [safe] (AddTag "kept")
  readSymbolicLink alias >>= (@?= hidden </> "other")
  if window == FailedSave then do
    refused result
    B.readFile file >>= (@?= bytes)
  else do
    result @?= Saved []
    stamp <- fingerprint safe
    checkRecords file (records' ++ [Bound safe stamp ["kept"]])
  (afterEdit,view) <- maybe (assertFailure "lost the observed claims before rereading") return next
  view M.! safe @?= Right ["kept" | window /= FailedSave]
  blocked file afterEdit visible
  fresh <- Taggy.scanWith rules [visible,safe]
  approved <- Taggy.review file fresh visible >>= either assertFailure return
  Taggy.adopt quiet file fresh approved >>= (@?= Saved [])
  (settled,latest) <- Taggy.initialView file afterEdit
  latest M.! visible @?= Right ["old"]
  Taggy.edit quiet file settled [visible] (AddTag "new") >>= (@?= Saved [])
