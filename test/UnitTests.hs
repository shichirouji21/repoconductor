{-# LANGUAGE OverloadedStrings #-}

module UnitTests (unitTests) where

import BindingTests (admissionTests)
import DigitsTests (digitsTests)
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import PolicyTests (policyTests)
import TransportTests (reachTests)
import Publish.Decide
import Publish.Diagnostic (redact, redactor)
import Publish.Model
import Publish.Parse
import Publish.Screen
import Publish.Text
import Data.List (inits, isInfixOf)
import Control.Exception (ErrorCall(..), IOException, throwIO, try)
import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import OS (Modes(..), acknowledges, drawPlaces, keepingModes, nothingReceived, placesFor, receive)
import TagFormatTests (tagFormatTests)
import Test.Tasty
import Test.Tasty.HUnit

unitTests :: TestTree
unitTests = testGroup "unit"
  [ admissionTests, policyTests, reachTests, modeTests, tagFormatTests, decisionTests, precedenceTests, contentTests, untrackedTests, parserTests, nameTests, terminalReportTests, maskingTests
  , messageTests, answerTests, comparisonTests, commitResultTests, obstacleTests, previewTests, reportTests, digitsTests ]

-- | What is left of an action when the terminal cannot be put back after it.
modeTests :: TestTree
modeTests = testGroup "terminal modes"
  [ testCase "a result survives every failure of the cleanup, and each step is tried" $
      forM_ [(d,r) | d <- [False,True], r <- [False,True]] $ \(noDiscard,noRestore) -> do
        (steps, modes) <- recorded False noDiscard noRestore
        (value, trouble) <- keepingModes modes (note steps "action" >> return 'x')
        value @?= 'x'
        readIORef steps >>= (@?= ["restore","discard","action","enter","look"])
        map (`isInfixOf` maybe "" id trouble) ["could not discard","could not restore"] @?= [noDiscard,noRestore]
        (trouble == Nothing) @?= not (noDiscard || noRestore)
  , testCase "an exception of the action stays the one that is thrown" $
      forM_ [False,True] $ \failing -> do
        (steps, modes) <- recorded False failing failing
        result <- try (keepingModes modes (note steps "action" >> throwIO (ErrorCall "primary")))
        either (\(ErrorCall why) -> why) (const "no exception") (result :: Either ErrorCall ((), Maybe String)) @?= "primary"
        readIORef steps >>= (@?= ["could not discard (user error (no discard)), could not restore (user error (no restore))" | failing]
          ++ ["restore","discard","action","enter","look"])
  , testCase "an interval that cannot begin runs no action and still puts the modes back" $ do
      (steps, modes) <- recorded True False False
      result <- try (keepingModes modes (note steps "action"))
      either (const True) (const False) (result :: Either IOException ((), Maybe String)) @?= True
      readIORef steps >>= (@?= ["restore","discard","enter","look"])
  ]
  where
    note steps what = modifyIORef' steps (what :)
    recorded noEntry noDiscard noRestore = do
      steps <- newIORef []
      let step broken what = note steps what >> when broken (ioError (userError ("no " ++ what)))
      return (steps, Modes { current = step False "look", enter = const (step noEntry "enter")
                           , leaving = [("discard", const (step noDiscard "discard")), ("restore", const (step noRestore "restore"))]
                           , complain = note steps })

-- | A repository with one changed file, one untracked file and nothing in the way.
ready :: Facts
ready = Facts
  { factPlace      = Right AtCandidate
  , factOperations = Right []
  , factUnmerged   = Right []
  , factHead       = Right (OnBranch "refs/heads/main" "c1")
  , factUpstream   = Right (RemoteUpstream "refs/remotes/origin/main" "c0" "origin" "refs/heads/main")
  , factRoute      = Right (Route "refs/remotes/origin/main" "origin" False)
  , factAddresses  = Right (Addresses "/r.git" ["/r.git"])
  , factDistance   = Right (Distance 2 0)
  , factChanges    = Right [Change "a" Modified InIndex]
  , factSkippedSubmodules = Right []
  , factUntracked  = Right (Untracked ["new"] [LeftOut "nest/" NestedRepository])
  }

plan :: Plan
plan = Plan
  { planBranch = "refs/heads/main", planHead = "c1", planUpstream = "refs/remotes/origin/main", planUpstreamCommit = "c0"
  , planRemote = "origin", planRemoteBranch = "refs/heads/main", planFetchAddress = "/r.git", planPushAddresses = ["/r.git"]
  , planChanges = [Change "a" Modified InIndex], planExisting = 2, planUntracked = 1, planLeftOut = [] }

decisionTests :: TestTree
decisionTests = testGroup "decision"
  [ testCase "a change is committed and pushed" $ decide TrackedOnly ready @?= Publish plan
  , testCase "untracked files join on request, and what cannot join is named" $
      decide WithUntracked ready @?= Publish plan
        { planChanges = [Change "a" Modified InIndex, Change "new" Added FromUntracked], planUntracked = 0
        , planLeftOut = [LeftOut "nest/" NestedRepository] }
  , testCase "without a change, existing commits are pushed" $
      decide TrackedOnly ready { factChanges = Right [] } @?= Publish plan { planChanges = [] }
  , testCase "without a change and in sync there is nothing to do" $
      decide TrackedOnly ready { factChanges = Right [], factDistance = Right (Distance 0 0) } @?= NothingToDo 1 []
  , testCase "an untracked file alone is something to do only on request" $ do
      let facts = ready { factChanges = Right [], factDistance = Right (Distance 0 0) }
      case decide WithUntracked facts of
        Publish p -> planChanges p @?= [Change "new" Added FromUntracked]
        other     -> assertFailure (show other)
  , row "a repository of someone else" ready { factPlace = Right (Elsewhere "/outer") } (Refused [NotItsOwnRepository "/outer"])
  , row "unmerged entries" ready { factUnmerged = Right ["a"] } (Refused [Unmerged ["a"]])
  , row "an unfinished operation" ready { factOperations = Right [InProgress Merge "MERGE_HEAD"] }
      (Refused [Unfinished (InProgress Merge "MERGE_HEAD")])
  , row "everything unsafe is named" ready
      { factUnmerged = Right ["a", "b"], factOperations = Right [InProgress CherryPick "CHERRY_PICK_HEAD", InProgress Sequence "sequencer"] }
      (Refused [ Unmerged ["a", "b"], Unfinished (InProgress CherryPick "CHERRY_PICK_HEAD")
               , Unfinished (InProgress Sequence "sequencer")])
  , row "a detached HEAD" ready { factHead = Right Detached } (Skipped HeadIsDetached)
  , row "no commit yet" ready { factHead = Right (Unborn "refs/heads/main") } (Skipped NoCommitYet)
  , row "no upstream" ready { factUpstream = Right NoUpstream } (Skipped HasNoUpstream)
  , row "a local upstream" ready { factUpstream = Right (LocalUpstream "refs/heads/x") } (Skipped (UpstreamIsLocal "refs/heads/x"))
  , row "an upstream that is gone" ready { factUpstream = Right (GoneUpstream "refs/remotes/origin/main") }
      (Skipped (UpstreamIsGone "refs/remotes/origin/main"))
  , row "no push destination" ready { factRoute = Right (Route "" "origin" False) }
      (Skipped (PushGoesElsewhere "refs/remotes/origin/main" ""))
  , row "another push destination" ready { factRoute = Right (Route "refs/remotes/origin/x" "origin" False) }
      (Skipped (PushGoesElsewhere "refs/remotes/origin/main" "refs/remotes/origin/x"))
  , row "the same name at another remote" ready { factRoute = Right (Route "refs/remotes/origin/main" "fork" False) }
      (Skipped (PushGoesElsewhere "refs/remotes/origin/main" "refs/remotes/origin/main"))
  , row "a mirror" ready { factRoute = Right (Route "refs/remotes/origin/main" "origin" True) } (Skipped (RemoteIsMirror "origin"))
  , row "behind the upstream" ready { factDistance = Right (Distance 2 3) } (Skipped (IsBehind 3))
  ]

row :: String -> Facts -> Decision -> TestTree
row name facts expected = testCase name $ do
  decide TrackedOnly facts @?= expected
  decide WithUntracked facts @?= expected

-- | The first condition decides, and a fact that cannot be read refuses only where it is needed.
precedenceTests :: TestTree
precedenceTests = testGroup "order of the conditions"
  [ testCase "each unreadable fact refuses" $ sequence_
      [ decide TrackedOnly facts @?= Refused [Unreadable name] | (name, facts) <- broken ]
  , testCase "an unreadable fact that is not needed refuses nothing" $ do
      let unread = Left "unread"
          detached = ready { factHead = Right Detached, factUpstream = unread, factRoute = unread, factAddresses = unread
                           , factDistance = unread, factChanges = unread, factSkippedSubmodules = unread, factUntracked = unread }
      decide TrackedOnly detached @?= Skipped HeadIsDetached
      decide TrackedOnly ready { factUpstream = Right NoUpstream, factRoute = unread, factAddresses = unread }
        @?= Skipped HasNoUpstream
  , testCase "a stopped rebase is named, not only its detached HEAD" $
      decide TrackedOnly ready { factHead = Right Detached, factOperations = Right [InProgress Rebase "rebase-merge"] }
        @?= Refused [Unfinished (InProgress Rebase "rebase-merge")]
  , testCase "an operation is named before a missing upstream" $
      decide TrackedOnly ready { factUpstream = Right NoUpstream, factOperations = Right [InProgress Merge "MERGE_HEAD"] }
        @?= Refused [Unfinished (InProgress Merge "MERGE_HEAD")]
  , testCase "behind comes before a change" $
      decide TrackedOnly ready { factDistance = Right (Distance 0 1) } @?= Skipped (IsBehind 1)
  ]
  where
    broken =
      [ ("place", ready { factPlace = Left "place" }), ("operations", ready { factOperations = Left "operations" })
      , ("unmerged", ready { factUnmerged = Left "unmerged" }), ("head", ready { factHead = Left "head" })
      , ("upstream", ready { factUpstream = Left "upstream" }), ("route", ready { factRoute = Left "route" })
      , ("addresses", ready { factAddresses = Left "addresses" }), ("distance", ready { factDistance = Left "distance" })
      , ("changes", ready { factChanges = Left "changes" }), ("submodules", ready { factSkippedSubmodules = Left "submodules" })
      , ("untracked", ready { factUntracked = Left "untracked" }) ]

contentTests :: TestTree
contentTests = testGroup "content of the commit"
  [ testCase "a path with line counts is a change, one without is not" $
      changesOf [] [file "a", file "b"] [("a", Lines)] @?= [Change "a" Modified InIndex]
  , testCase "a binary file is open only if the status lists it" $ do
      openQuestions (statusOf [("x", entry '.' 'M')]) ([file "x", file "y"], Map.fromList [("x", BinaryContent), ("y", BinaryContent)])
        @?= [("x", "h")]
      changesOf [("x", entry '.' 'M')] [file "x", file "y"] [("x", BinaryContent), ("y", BinaryContent)]
        @?= [Change "x" Modified InIndex]
      fst (commitChanges (Set.fromList ["x"]) Set.empty (statusOf [("x", entry 'M' 'M')]) ([file "x"], Map.fromList [("x", BinaryContent)]))
        @?= []
  , testCase "modes decide the kind" $ do
      kindBetween "000000" "100644" @?= Just Added
      kindBetween "100644" "000000" @?= Just Deleted
      kindBetween "100644" "100755" @?= Just Modified
      kindBetween "100644" "120000" @?= Just TypeChanged
      kindBetween "160000" "100644" @?= Just TypeChanged
      kindBetween "000000" "000000" @?= Nothing
  , testCase "a mode change needs no line counts" $
      changesOf [] [TreeChange "100644" "100755" "h" "a"] [] @?= [Change "a" Modified InIndex]
  , testCase "an ignored submodule counts only as far as it is staged" $ do
      let moved x = statusOf [("sub", StatusEntry x 'M' True "160000")]
          listed = ([TreeChange "160000" "160000" "h" "sub"], Map.empty)
          ignored = Set.fromList ["sub"]
      commitChanges Set.empty ignored (moved '.') listed @?= ([], [LeftOut "sub" IgnoredSubmodule])
      commitChanges Set.empty ignored (moved 'M') listed @?= ([Change "sub" Modified InIndex], [])
      commitChanges Set.empty ignored (moved 'M') ([], Map.empty) @?= ([Change "sub" Modified InIndex], [])
      commitChanges Set.empty Set.empty (moved '.') listed @?= ([Change "sub" Modified InIndex], [])
  ]
  where
    file = TreeChange "100644" "100644" "h"
    entry x y = StatusEntry x y False "100644"
    changesOf entries raw counts = fst (commitChanges Set.empty Set.empty (statusOf entries) (raw, Map.fromList counts))

statusOf :: [(Path, StatusEntry)] -> Status
statusOf entries = Status "c1" Nothing (Map.fromList entries) [] []

untrackedTests :: TestTree
untrackedTests = testCase "untracked files that cannot be added one by one are left out with the reason" $
  untrackedParts status @?= Untracked ["d.txt", "free/x"]
    [ LeftOut "nest/" NestedRepository, LeftOut "kept" RemovedFromIndex, LeftOut "d" BlockedByTrackedPath
    , LeftOut "f/x" BlockedByTrackedPath ]
  where
    status = (statusOf [ ("kept", StatusEntry 'D' '.' False "000000"), ("d/x", StatusEntry '.' 'D' False "100644")
                       , ("f", StatusEntry '.' 'D' False "100644"), ("free", StatusEntry 'D' '.' False "000000") ])
      { statusUntracked = ["nest/", "kept", "d", "d.txt", "f/x", "free/x"] }

parserTests :: TestTree
parserTests = testGroup "Git's output"
  [ testCase "status" $
      parseStatus (records
        [ "# branch.oid " <> object40, "# branch.head main", "# branch.upstream origin/main", "# branch.ab +12 -3"
        , ordinary object40 <> "with space  and more", conflict object40 <> "con flict"
        , "? new\nline", "? nest/" ])
        @?= Right (Status object40 (Just (Distance 12 3))
              (Map.fromList [("with space  and more", StatusEntry '.' 'M' False "100644")]) ["con flict"] ["new\nline", "nest/"])
  , testCase "a status record of an unknown kind is an error" $
      parseStatus (records (branch object40 ++ [malformed])) @?= Left "git status: unexpected record"
  , testCase "status distinguishes line counts from complete raw path evidence" $ do
      let actual = branch object64 ++ ["# branch.future evidence", ordinary object64 <> " tracked name",
            conflict object64 <> "odd name", "? untracked"]
          rename = "2 R. N... 100644 100644 100644 " <> object64 <> " " <> object64 <> " R100 \"new\\tname\"\told"
          copy = "2 C. N... 100644 100644 100644 " <> object64 <> " " <> object64 <> " C75 copied\toriginal"
          linesOf rows = B.intercalate "\n" rows <> "\n"
          invalid = Left "git status: unexpected record"
      parseStatusSummary (linesOf (actual ++ [rename, copy, "! ignored"]))
        @?= Right (Summary "main" object64 Nothing Nothing 5 1)
      parseStatusSummary (linesOf (actual ++ ["fatal: not a change"])) @?= invalid
      parseStatusSummary (linesOf actual <> "fatal: unfinished") @?= Left "git status: incomplete records"
      parseStatusSummary (linesOf (actual ++ [B.takeWhile (/= 9) rename])) @?= invalid
      parseStatusSummary (linesOf (actual ++ [ordinary object40 <> "wrong width"])) @?= invalid
      parseStatusSummary (linesOf (actual ++ ["# branch.ab ++5 -0"])) @?= Left "git status: unexpected ahead and behind counts"
      parseStatusSummary (linesOf ["# branch.oid (initial)", "# branch.head main"])
        @?= Right (Summary "main" "(initial)" Nothing Nothing 0 0)
      parseStatusSummary (linesOf ["# branch.oid " <> object40, "# branch.head (detached)"])
        @?= Right (Summary "(detached)" object40 Nothing Nothing 0 0)
      parseStatus (records actual <> "? clipped") @?= Left "git status: incomplete records"
      parseStatus (records (actual ++ ["? "])) @?= invalid
      (statusUntracked <$> parseStatus (records (actual ++ ["?  literal\nwith\ttab"])))
        @?= Right ["untracked", " literal\nwith\ttab"]
  , testCase "changes with counts, a path that looks like a record included" $
      parseChanges (records
        [ ":100644 100644 " <> object40 <> " " <> zero40 <> " M", ":odd\tname"
        , ":000000 120000 " <> zero40 <> " " <> object40 <> " A", "link", "3\t0\t:odd\tname", "-\t-\tlink" ])
        @?= Right ( [TreeChange "100644" "100644" object40 ":odd\tname", TreeChange "000000" "120000" zero40 "link"]
                  , Map.fromList [(":odd\tname", Lines), ("link", BinaryContent)] )
  , testCase "malformed change records identify the protocol without echoing machine bytes" $ do
      let raw = ":100644 100755 " <> object64 <> " " <> zero64 <> " M"
      parseChanges (records [raw]) @?= Left "git diff: unexpected record"
      parseChanges (records [malformed]) @?= Left "git diff: unexpected record"
      parseRawChanges (records [malformed]) @?= Left "git diff-tree: unexpected record"
      parseRawChanges (records [":" <> malformed, "a"]) @?= Left "git diff: unexpected record"
      parseRawChanges (records [":no no bad bad M", "irrelevant"]) @?= Left "git diff: unexpected record"
      parseRawChanges (raw <> "\0odd\t\npath") @?= Left "git diff-tree: incomplete records"
      parseRawChanges (records [raw, "odd\t\npath"]) @?= Right [TreeChange "100644" "100755" object64 "odd\t\npath"]
      parseChanges (records [raw, "a", "one\t-\ta"]) @?= Left "git diff: unexpected record"
  , testCase "staged listing preserves exact paths after a verified record header" $ do
      let first = "error: index unavailable\n-suffix\t\xff"
          second = "worker\twith space"
          header size stage = "100644 " <> B.replicate size 97 <> " " <> stage <> "\t"
          invalid = Left "Git ls-files returned incomplete or invalid index data"
      parseStagedPaths (records [header 40 "1" <> first, header 40 "2" <> first,
        header 64 "0" <> second]) @?= Right [first, first, second]
      parseStagedPaths "" @?= Right []
      parseStagedPaths (header 40 "0" <> first) @?= invalid
      parseStagedPaths (records [header 40 "4" <> first]) @?= invalid
      parseStagedPaths (records [header 40 "0"]) @?= invalid
      parseStagedPaths (records [first]) @?= invalid
  , testCase "configuration" $
      parseConfig (records ["push.recursesubmodules\ncheck", "submodule.recurse", "x.y\na\nb"])
        @?= [("push.recursesubmodules", Just "check"), ("submodule.recurse", Nothing), ("x.y", Just "a\nb")]
  , testCase "exact descriptions require one complete usable tag name" $ do
      let names = ["release-0-g1234", "nested/outer", "middle./end", "rel\xc3\xa9\&ase", "@", "-raw", "odd\xff"]
          invalid = ["", "tag", "tag\r\n", "tag\nother\n", "fatal: unable to inspect tag\n", "a b\n", "..\n",
            "one/.hidden\n", "one/name.lock/two\n", "one//two\n", "trailing.\n", "one@{two\n", "tag\0rest\n"]
      map parseExactTag (map (<> "\n") names) @?= map Right names
      map parseExactTag invalid @?= map (const (Left "Git did not name the exact tag")) invalid
      validFullRef "refs/heads/MERGE_HEAD" @?= True
      validFullRef "MERGE_HEAD" @?= False
  , testCase "a quoted path is one line and reversible" $
      quotedPath "a \"b\"\\\n\xff" @?= "\"a \\042b\\042\\134\\012\\377\""
  ]
  where
    records = B.concat . map (<> "\0")
    branch object = ["# branch.oid " <> object, "# branch.head main"]
    ordinary object = "1 .M N... 100644 100644 100644 " <> object <> " " <> object <> " "
    conflict object = "u UU N... 100644 100644 100644 100644 " <> object <> " " <> object <> " " <> object <> " "
    malformed = "2 " <> B.replicate 44 120 <> "SYNTHETIC-RAW-RECORD"
    object40 = B.replicate 40 97
    zero40 = B.replicate 40 48
    object64 = B.replicate 64 97
    zero64 = B.replicate 64 48

nameTests :: TestTree
nameTests = testGroup "names on the screen"
  [ testCase "literal reference-like names and literal quotes are distinct" $ do
      showRepository Utf8 "[#2] project" @?= "\"[#2] project\""
      showRepository Utf8 "\"[#2] project\"" @?= "\"\\\"[#2] project\\\"\""
  , testCase "ordinary names stay as they are" $ do
      showName Utf8 "src/Main file.hs" @?= "src/Main file.hs"
      showName Utf8 "caf\xc3\xa9" @?= "caf\233"
  , testCase "what acts on the terminal is spelled out" $ do
      showName Utf8 "a\ESC[2Jb" @?= "\"a\\x1b[2Jb\""
      showName Utf8 "a\nb\tc\rd" @?= "\"a\\nb\\tc\\x0dd\""
      showName Utf8 "a\xc2\x9b\&b" @?= "\"a\\u{9b}b\""
      showName Utf8 "safe\xe2\x80\xaegnp.exe" @?= "\"safe\\u{202e}gnp.exe\""
  , testCase "different names never look the same" $ do
      showName Utf8 " a" @?= "\" a\""
      showName Utf8 "a\\nb" @?= "\"a\\\\nb\""
      showName Utf8 "\"a\"" @?= "\"\\\"a\\\"\""
      showName Utf8 "" @?= "\"\""
      showName Utf8 "b\xff\x64" @?= "\"b\\xffd\""
      showName Utf8 "b\\xffd" @?= "\"b\\\\xffd\""
      showName Utf8 "a\xc2\xa0\&b" @?= "\"a\\u{a0}b\""
  , testCase "a terminal without UTF-8 gets ASCII" $
      showName AsciiOnly "caf\xc3\xa9" @?= "\"caf\\u{e9}\""
  , testCase "running text keeps its lines and loses its power" $
      showText Utf8 "one\r\ntwo\ESC[31m red\nback\\slash" @?= ["one", "two\\x1b[31m red", "back\\slash"]
  ]

-- | The answer that opens the question of Commit & Push on Linux.
terminalReportTests :: TestTree
terminalReportTests = testGroup "reports from a terminal"
  [ testCase "only the whole row counts, in its order and with nothing foreign in it" $ do
      let places = [(2, 1), (40, 100), (2, 1), (7, 5)]
          whole = ["\ESC[2;1R", "\ESC[40;100R", "\ESC[2;1R", "\ESC[7;5R"]
          sentBytes = foldl (receive (length places)) nothingReceived
          opens sent = places `acknowledges` sentBytes (B.unpack (B.concat sent))
      map opens
        [ whole, "y" : whole, "\ESC" : whole, "\ESC[2;" : whole, "\ESC[1;2R" : whole, take 2 whole ++ whole, whole ++ whole
        , concatMap (\report -> ["y", report]) whole, ["\ESC[2;1Ry\ESC[A\ESC[40;100R\ESCOR\ESC[2;1R\195\169\ESC[7;5R"] ]
        @?= replicate 9 True
      [n | (n, part) <- zip [0 :: Int ..] (inits (B.unpack (B.concat whole)))
         , places `acknowledges` sentBytes part] @?= [B.length (B.concat whole)]
      map opens
        [ [], drop 1 whole, reverse whole, take 2 whole ++ ["\ESC[1;1R"] ++ drop 2 whole, init whole ++ ["\ESC[7;6R"]
        , init whole ++ ["[7;5R"], init whole ++ ["\ESC[7;5"], init whole ++ ["\ESC[+7;5R"], init whole ++ ["\ESC[7;5;1R"]
        , init whole ++ ["\ESC[;5R"], init whole ++ ["\ESC[7;R"], init whole ++ ["\ESC[ 7;5R"], init whole ++ ["\ESC[7;5r"] ]
        @?= replicate 13 False
  , testCase "places: at least 2^128 rows of them, inside the window and never in its first line" $ do
      map (fmap fst . placesFor) [(0, 0), (-1, 9), (100, 0), (100, 1), (15, 2), (5, 4)] @?= replicate 6 Nothing
      forM_ [(16, 2), (1, 17), (80, 24), (100, 40), (256, 257), (65535, 65535)] $ \(columns, rows) -> case placesFor (columns, rows) of
        Nothing -> assertFailure ("too small: " ++ show (columns, rows))
        Just (count, place) -> do
          let choices = toInteger columns * toInteger (rows - 1)
          assertBool (show (columns, rows, count)) (choices ^ count >= (2 :: Integer) ^ (128 :: Int) && count <= 32)
          [place 0, place (choices - 1), place choices] @?= [(2, 1), (rows, columns), (2, 1)]
          let some = [place number | number <- take 5000 [0 ..], number < choices]
          Set.size (Set.fromList some) @?= length some
          assertBool "a place outside" (all (\(line, column) -> line >= 2 && line <= rows && column >= 1 && column <= columns) some)
  , testCase "no places without a usable size or without enough random bytes" $ do
      let size = Just (100, 40)
      forM_ ["/dev/null", "/there/is/none", "/"] $ \source ->
        drawPlaces source size >>= (@?= Left "the system gave no random numbers")
      forM_ [Nothing, Just (0, 0), Just (100, 1)] $ \bad ->
        drawPlaces "/dev/urandom" bad >>= (@?= Left "the size of the terminal is unknown or too small")
      drawPlaces "/dev/zero" size >>= (@?= Right (replicate 11 (2, 1)))
      one <- drawPlaces "/dev/urandom" size
      other <- drawPlaces "/dev/urandom" size
      assertBool "the same places twice" (one /= other)
  ]

maskingTests :: TestTree
maskingTests = testGroup "secrets in addresses"
  [ testCase "addresses" $ mapM_ (\(address, shown) -> maskAddress address @?= shown)
      ([ ("https://user:password@host/p", "https://***@host/p")
       , ("https://token@host/p", "https://***@host/p")
       , ("HTTPS://token@host/p", "HTTPS://***@host/p")
       , ("http://u:p@ss@host/p", "http://***@host/p")
       , ("ssh://user:password@host/p", "ssh://user:***@host/p")
       , ("ssh://git@host/p", "ssh://git@host/p")
       , ("git@host:org/repo.git", "git@host:org/repo.git")
       , ("https://host/@scope/p", "https://host/@scope/p")
       , ("/a/b@c:d", "/a/b@c:d") ] :: [(ByteString, ByteString)])
  , testCase "a secret is masked wherever it occurs, in its decoded form, too" $ do
      maskSecrets ["https://me:p%40ss@host/p"] "to https://me:p%40ss@host/p with p@ss"
        @?= "to https://***@host/p with ***"
      maskSecrets ["ssh://git:pw@host/p"] "git says pw" @?= "git says ***"
      maskSecrets ["ssh://git@host/p", "/local"] "git says no" @?= "git says no"
  , testCase "a query or fragment is private even without a password" $ do
      maskAddress "https://host/project?token=sample&sig=another#section" @?= "https://host/project?***#***"
      maskAddress "ssh://git:example@host:2222/path#section" @?= "ssh://git:***@host:2222/path#***"
      maskAddress "https://owner@host/git?p=https://redirect" @?= "https://***@host/git?***"
      maskAddress "/real/path#part?name" @?= "/real/path#part?name"
      let old = "https://host/path?token=BE%47IN&key=SE%43OND#TH%49RD"
      maskSecrets [old] "BE%47IN BEGIN SE%43OND SECOND TH%49RD THIRD" @?= "*** *** *** *** *** ***"
  , testCase "every read split protects credentials before sampling" $ do
      let urls = "fatal: url=https://owner:p(a)'ss@host/path?token=FIRST#SECOND remote refused\n"
              <> "To <file://git:THIRD@host/p> stderr\nssh://git@host/p\n"
              <> "remote:\ESC[31mHTTP://opaque" <> B.singleton 160 <> "suffix@host/path\n"
          safe = "fatal: url=https://***@host/path?***#*** remote refused\n"
              <> "To <file://git:***@host/p> stderr\nssh://git@host/p\n"
              <> "remote:\ESC[31mHTTP://***@host/path\n"
      maskAddressesIn urls @?= safe
      allSplits [] urls safe
      allSplits ["https://host/path?token=BE%20GIN#AN%44"]
        "BE%20GIN BE GIN AN%44 AND\nfatal: missing helper" "*** *** *** ***\nfatal: missing helper"
  , testCase "known values cannot obscure a second URL before it is masked" $ do
      let known = ["https://known:tt@host/p"]
          message = "tt url=https://FRESH:OTHER@host/repo?secret=THIRD declined"
      forM_ [0 .. B.length message] $ \at -> do
        let output = splitAtByte known at message
        assertBool "a sensitive portion survived" (not (any (`B.isInfixOf` output) ["FRESH","OTHER","THIRD"]))
        assertBool "lost the cause" ("declined" `B.isInfixOf` output)
  , testCase "no incomplete or overlong URL fragment is released" $ do
      let first = "fatal: url=https://private"
          (prefix, state, _) = redact False first (redactor [])
          (more, next, clipped) = redact False (B.replicate 9000 120) state
          (end, _, _) = redact True "@host/repo?token=sample denied" next
      prefix @?= "fatal: "
      more @?= ""
      clipped @?= True
      end @?= "[overlong diagnostic token omitted] denied"
  , testCase "a malformed credential reply is withheld through the line ending" $ do
      allSplits []
        "warning: invalid credential line: FIRST has spaces\npassword=SECOND with spaces\r\nfatal: helper failed\n"
        "warning: invalid credential line: ***\npassword=***\r\nfatal: helper failed\n"
      let long = "password=" <> B.replicate 9000 120 <> " MORE\nfatal: helper failed"
      forM_ [1, 4096, 4097, 8192] $ \at ->
        splitAtByte [] at long @?= "[overlong diagnostic token omitted]\nfatal: helper failed"
  ]
  where
    splitAtByte known at bytes =
      let (left, right) = B.splitAt at bytes
          (prefix, state, _) = redact False left (redactor known)
          (suffix, _, _) = redact True right state
      in prefix <> suffix
    allSplits known bytes expected =
      forM_ [0 .. B.length bytes] $ \at -> assertEqual ("split at " ++ show at) expected (splitAtByte known at bytes)

messageTests :: TestTree
messageTests = testCase "a message needs something besides white space" $
  map usableMessage ["", "   ", "\t \160", "x", " x "] @?= [False, False, False, True, True]

answerTests :: TestTree
answerTests = testCase "only y confirms, and only where there is something to publish" $ do
  [key | key <- Nothing : map Just ['\0' .. '\255'], answerFor True key == Confirm] @?= [Just 'y']
  [key | key <- Nothing : map Just ['\0' .. '\255'], answerFor False key == Confirm] @?= []
  [key | publishable <- [True, False], key <- Nothing : map Just ['\0' .. '\255'], answerFor publishable key == SwitchUntracked]
    @?= [Just 'u', Just 'u']

comparisonTests :: TestTree
comparisonTests = testGroup "comparison with the confirmed plan"
  [ testCase "the same state is no difference" $ changedSince plan (Publish plan) @?= []
  , testCase "each part that the preview showed counts on its own" $
      [changedSince plan (Publish changed) | (changed, _) <- parts] @?= [[difference] | (_, difference) <- parts]
  , testCase "the number of untracked files left out is information only" $
      changedSince plan (Publish plan { planUntracked = 7 }) @?= []
  , testCase "a repository that would not be published any more" $
      changedSince plan (Skipped (IsBehind 1)) @?= [NowDecided (Skipped (IsBehind 1))]
  , testCase "appeared and gone paths are told apart" $
      changedSince plan (Publish plan { planChanges = [Change "a" Deleted InIndex] })
        @?= [PathsNow [Change "a" Deleted InIndex] [Change "a" Modified InIndex]]
  ]
  where
    parts =
      [ (plan { planBranch = "refs/heads/x" }, NowOnBranch "refs/heads/x"), (plan { planHead = "c9" }, HeadNowAt "c9")
      , (plan { planUpstream = "refs/remotes/origin/x" }, UpstreamNow "refs/remotes/origin/x")
      , (plan { planRemote = "fork" }, UpstreamNow (planUpstream plan)), (plan { planRemoteBranch = "refs/heads/x" }, UpstreamNow (planUpstream plan))
      , (plan { planUpstreamCommit = "c8" }, UpstreamNowAt "c8"), (plan { planPushAddresses = ["/x"] }, PushesNowTo ["/x"])
      , (plan { planExisting = 3 }, ExistingNow 3), (plan { planChanges = [] }, PathsNow [] [Change "a" Modified InIndex])
      , (plan { planLeftOut = [LeftOut "n/" NestedRepository] }, LeftOutNow [LeftOut "n/" NestedRepository]) ]

commitResultTests :: TestTree
commitResultTests = testCase "a commit counts only if the command succeeded and HEAD moved" $ do
  commitResult True  "c1" (Just "c2") @?= CommitCreated "c2"
  commitResult False "c1" (Just "c1") @?= CommitNotCreated
  commitResult False "c1" (Just "c2") @?= CommitContradicts (Just "c2")
  commitResult True  "c1" (Just "c1") @?= CommitContradicts (Just "c1")
  commitResult True  "c1" Nothing     @?= CommitContradicts Nothing
  commitResult False "c1" Nothing     @?= CommitContradicts Nothing

obstacleTests :: TestTree
obstacleTests = testGroup "the check before the push"
  [ testCase "a commit as confirmed" $ obstacles plan "c2" (Just made) now @?= []
  , testCase "existing commits as confirmed" $ obstacles plan "c1" Nothing now { branchCommit = Right "c1" } @?= []
  , testCase "fewer paths than confirmed are fine" $ obstacles plan "c2" (Just made { commitPaths = Right [] }) now @?= []
  , one "another branch" made now { checkedOut = Right (Just "refs/heads/x") } (OtherBranchCheckedOut (Just "refs/heads/x"))
  , one "no branch" made now { checkedOut = Right Nothing } (OtherBranchCheckedOut Nothing)
  , one "the branch moved on" made now { branchCommit = Right "c3" } (BranchPointsElsewhere "c3")
  , one "another parent" made { commitParents = Right ["c0"] } now (OtherParents ["c0"])
  , one "a merge" made { commitParents = Right ["c1", "c0"] } now (OtherParents ["c1", "c0"])
  , one "a path that was not confirmed" made { commitPaths = Right [(Change "b" Modified InIndex, False)] } now
      (UnconfirmedPaths [Change "b" Modified InIndex])
  , one "another kind of change" made { commitPaths = Right [(Change "a" Deleted InIndex, False)] } now
      (UnconfirmedPaths [Change "a" Deleted InIndex])
  , one "another address" made now { addressesNow = Right ["/r.git", "/x"] } (OtherAddresses ["/r.git", "/x"])
  , one "an unreadable address" made now { addressesNow = Left "no" } (CannotCheck "no")
  , one "unreadable parents" made { commitParents = Left "no" } now (CannotCheck "no")
  , one "unreadable paths" made { commitPaths = Left "no" } now (CannotCheck "no")
  , one "an unreadable branch" made now { branchCommit = Left "no" } (CannotCheck "no")
  , one "an unreadable HEAD" made now { checkedOut = Left "no" } (CannotCheck "no")
  , testCase "an untracked file that became a repository of its own" $ do
      let named = plan { planChanges = [Change "new" Added FromUntracked] }
          commit submodule = Just made { commitPaths = Right [(Change "new" Added InIndex, submodule)] }
      obstacles named "c2" (commit False) now @?= []
      obstacles named "c2" (commit True) now @?= [UnconfirmedPaths [Change "new" Added InIndex]]
  ]
  where
    made = NewCommit { commitParents = Right ["c1"], commitPaths = Right [(Change "a" Modified InIndex, False)] }
    now = BeforePush { checkedOut = Right (Just "refs/heads/main"), branchCommit = Right "c2", addressesNow = Right ["/r.git"] }
    one name commit state expected = testCase name $ obstacles plan "c2" (Just commit) state @?= [expected]

previewTests :: TestTree
previewTests = testGroup "preview"
  [ testCase "the whole of it" $ previewLines Utf8 TrackedOnly "Fix it" decisions @?=
      [ "Commit message: Fix it"
      , "Includes: all staged and unstaged changes to tracked files. Untracked files are NOT included."
      , ""
      , "Excluded from publication (2):"
      , "  notes"
      , "      skipped: its branch has no upstream"
      , "  old"
      , "      refused: 2 paths with unresolved conflicts: x, \"y \""
      , "      merge in progress (MERGE_HEAD)"
      , ""
      , "Nothing to do (1):"
      , "  site"
      , "      in sync with its upstream as last fetched; 2 untracked files, not included"
      , ""
      , "Will be changed (2):"
      , "  api"
      , "      main -> origin/main"
      , "      pushes to: https://***@host/r.git"
      , "      pushes to: /second.git"
      , "      new commit, 4 paths:"
      , "        added         \"n\\nl\""
      , "        deleted       d"
      , "        type changed  t"
      , "        added         u  (untracked)"
      , "      2 existing local commits, published with it"
      , "      1 untracked file, not included"
      , "      left out: nest/  (a Git repository of its own)"
      , "  tool"
      , "      main -> origin/main"
      , "      no new commit"
      , "      1 existing local commit"
      , "" ]
  , testCase "the policy line and the question say when untracked files are included" $ do
      assertBool "policy" ("Untracked files are INCLUDED" `isInfixOf` unlines (previewLines Utf8 WithUntracked "x" []))
      questionLine TrackedOnly 2 @?= "Publish 2 repositories, tracked files only? y = yes, u = include untracked files, any other key = cancel: "
      questionLine WithUntracked 1 @?= "Publish 1 repository, untracked files included? y = yes, u = leave untracked files out, any other key = cancel: "
      questionLine TrackedOnly 0 @?= "Nothing to publish. u = include untracked files, any other key = back: "
  , testCase "every reason has words of its own" $ do
      let reasons = [ Unreadable "broken", NotItsOwnRepository "/top", Unmerged ["x"], HeadIsDetached, NoCommitYet, HasNoUpstream
                    , UpstreamIsLocal "refs/heads/x", UpstreamIsGone "refs/remotes/origin/x", PushGoesElsewhere "refs/remotes/origin/x" ""
                    , PushGoesElsewhere "refs/remotes/origin/x" "refs/remotes/fork/x", RemoteIsMirror "origin", IsBehind 3 ]
                    ++ [ Unfinished (InProgress operation "M")
                       | operation <- [Merge, CherryPick, Revert, Rebase, ApplyPatches, RebaseOrApplyPatches, Sequence, Bisect] ]
          texts = [unlines (previewLines Utf8 TrackedOnly "x" [("r", Refused [reason])]) | reason <- reasons]
      length (Set.fromList texts) @?= length reasons
  , testCase "repositories never look the same" $ do
      identities Utf8 "/root" ["/root/x/app", "/root/y/app"] @?= [("/root/x/app", "x/app"), ("/root/y/app", "y/app")]
      identities Utf8 "/some/tool/" ["/some/tool"] @?= [("/some/tool", "tool (the scan root itself)")]
      -- A byte the locale cannot decode arrives as a character of its own.
      map snd (identities Utf8 "/r" ["/r/a\ESCb", "/r/a\xdcff\&b"]) @?= ["\"a\\x1bb\"", "\"a\\xffb\""]
  ]
  where
    decisions =
      [ ("notes", Skipped HasNoUpstream), ("api", Publish plan
          { planPushAddresses = ["https://me:pw@host/r.git", "/second.git"], planLeftOut = [LeftOut "nest/" NestedRepository]
          , planChanges = [Change "n\nl" Added InIndex, Change "d" Deleted InIndex, Change "t" TypeChanged InIndex, Change "u" Added FromUntracked] })
      , ("site", NothingToDo 2 []), ("old", Refused [Unmerged ["x", "y "], Unfinished (InProgress Merge "MERGE_HEAD")])
      , ("tool", Publish plan { planChanges = [], planExisting = 1, planUntracked = 0 }) ]

reportTests :: TestTree
reportTests = testGroup "report"
  [ testCase "every outcome has words of its own" $
      concat [reportLines Utf8 [("r", Just plan, outcome)] | outcome <- outcomes] @?= concat
        [ ["Commit & Push:", "  r"] ++ map ("      " ++) text
        | text <-
            [ ["nothing to do"]
            , ["skipped: its branch has no upstream"]
            , ["refused: merge in progress (MERGE_HEAD)"]
            , ["refused: changed since the preview", "  HEAD is now c9", "  now also: deleted       b"]
            , ["publication not started: the branch moved"]
            , ["committed 0123456789 and pushed to origin/main, with 2 existing commits"]
            , ["pushed 1 existing commit to origin/main"]
            , ["commit not created: no", "why"]
            , ["commit not created: no", "  Git refused to take the added files out of the index again; still there: x, y"]
            , ["unclear: the commit command failed, HEAD was c1 and is c2; nothing was pushed", "  killed"]
            , [ "unclear: the commit command reported success, HEAD was c1 and is unreadable; nothing was pushed", "  odd"
              , "  RepoConductor added these files to the index; they may still be staged: x" ]
            , [ "unclear: the commit command failed, HEAD was c1 and is c2; nothing was pushed", "  no"
              , "  RepoConductor added these files to the index; they may still be staged: secret.env" ]
            , [ "unclear: the commit command reported success, HEAD was c1 and is c1; nothing was pushed", "  odd"
              , "  Git refused to take the added files out of the index again; still there: x" ]
            , [ "committed c2, push failed, remote state unknown", "  check the destination before retrying", "  rejected"
              , "  the branch is 3 commits ahead of origin/main" ]
            , [ "push failed, remote state unknown", "  check the destination before retrying", "  rejected"
              , "  how far the branch is ahead could not be read" ]
            , [ "committed c2, but NOT pushed; the commit is kept", "  it is not what was confirmed, so it was not pushed:"
              , "  not confirmed:", "    added         extra", "  the branch is 1 commit ahead of origin/main"
              , "  a later Commit & Push would offer this commit as an existing one" ]
            , [ "commit not attempted; nothing was pushed", "index add failed: no", "why", "  affected paths still staged: x" ]
            , [ "commit not created: no", "index cleanup failed: no", "  Index readback (git ls-files): unread"
              , "  could not read the index; affected paths may be staged: x" ]
            , ["RepoConductor failed here; check this repository yourself: oops"] ] ]
  , testCase "with several addresses the ahead count is said to prove nothing" $ do
      let text = unlines (reportLines Utf8 [("r", Just plan { planPushAddresses = ["/a", "/b"] }, NotPushed (Just "c2") (PushFailed "no") (Right 0))])
      assertBool text ("updates may be partial, check every destination" `isInfixOf` text)
      assertBool text ("that cannot tell which addresses were updated" `isInfixOf` text)
  , testCase "what Git says loses secrets and power over the terminal" $
      reportLines Utf8 [("r", Just plan { planPushAddresses = ["https://me:pa%24s@host/r"] }
                        , NotPushed Nothing (PushFailed "to https://me:pa%24s@host/r\n\ESC[2Jpa$s ssh://u:other@h/x")
                            (Left "read failed pa$s\n\ESC[2Jreadback"))]
        @?= [ "Commit & Push:", "  r", "      push failed, remote state unknown", "        check the destination before retrying"
            , "        to https://***@host/r", "        \\x1b[2J*** ssh://u:***@h/x"
            , "        how far the branch is ahead could not be read", "        Distance readback (git rev-list): read failed ***"
            , "        \\x1b[2Jreadback" ]
  , testCase "compact publish evidence belongs to the actual stage and observed result" $ do
      let prior = NotCommitted "earlier refusal\nreview the title" []
          render = compactOutcome Utf8 (Just plan)
      render (IncompleteIndexInput (Just prior) "cleanup failed" (Staged ["new", "other"]))
        @?= ("Incomplete cleanup feed | 2 still staged", ["cleanup failed"])
      render (IncompleteIndexInput Nothing "writer stopped" (Staged []))
        @?= ("Incomplete add feed | none staged", ["writer stopped"])
      render (IncompleteIndexInput (Just prior) "cleanup failed" (PossiblyStaged ["new"] "index unavailable"))
        @?= ("Incomplete cleanup feed | 1 may be staged", ["cleanup failed"])
      render (ChangedSince [HeadNowAt "c9"]) @?= ("Refused after the preview", ["HEAD is now c9"])
      render (NotStarted "the branch moved") @?= ("Publication not started", ["the branch moved"])
      render (IndexFailed Nothing "late failure" (Staged ["new", "other"]))
        @?= ("Index add failed, no commit | 2 still staged", ["late failure"])
      render (IndexFailed (Just prior) "late failure" (PossiblyStaged ["new"] "index unavailable"))
        @?= ("Index cleanup failed, no commit | 1 may be staged", ["late failure"])
      render (CommitUnclear True Nothing "Git succeeded\nHEAD unavailable" (Staged []))
        @?= ("Commit unclear, no push", ["HEAD could not be read"])
      render (NotPushed (Just "c2") (HeldBack [OtherBranchCheckedOut (Just "refs/heads/side")]) (Left ""))
        @?= ("Committed but NOT pushed | held back", ["now checked out: side"])
      compactOutcome Utf8 (Just plan { planPushAddresses = ["https://me:secret@host/r"] })
        (NotPushed (Just "c2") (PushFailed "rejected https://me:secret@host/r\n\ESC[2J") (Left ""))
        @?= ("Committed, push failed, remote state unknown", ["rejected https://***@host/r", "\\x1b[2J"])
  ]
  where
    outcomes =
      [ AsPreviewed (NothingToDo 0 []), AsPreviewed (Skipped HasNoUpstream)
      , AsPreviewed (Refused [Unfinished (InProgress Merge "MERGE_HEAD")])
      , ChangedSince [HeadNowAt "c9", PathsNow [Change "b" Deleted InIndex] []], NotStarted "the branch moved"
      , Published (Just "0123456789abcdef") 2, Published Nothing 1
      , NotCommitted "no\nwhy" [], NotCommitted "no" ["x", "y"], CommitUnclear False (Just "c2") "killed" (Staged [])
      , CommitUnclear True Nothing "odd" (Staged ["x"]), CommitUnclear False (Just "c2") "no" (Staged ["secret.env"])
      , CommitUnclear True (Just "c1") "odd" (Staged ["x"])
      , NotPushed (Just "c2") (PushFailed "rejected") (Right 3), NotPushed Nothing (PushFailed "rejected") (Left "")
      , NotPushed (Just "c2") (HeldBack [UnconfirmedPaths [Change "extra" Added InIndex]]) (Right 1)
      , IndexFailed Nothing "no\nwhy" (Staged ["x"]), IndexFailed (Just (NotCommitted "no" [])) "no" (PossiblyStaged ["x"] "unread")
      , Broken "oops" ]
