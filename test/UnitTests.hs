{-# LANGUAGE OverloadedStrings #-}

module UnitTests (unitTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Publish.Decide
import Publish.Model
import Publish.Parse
import Publish.Text
import Test.Tasty
import Test.Tasty.HUnit

unitTests :: TestTree
unitTests = testGroup "unit"
  [ decisionTests, precedenceTests, contentTests, untrackedTests, parserTests, nameTests, maskingTests ]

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
        [ "# branch.oid c1", "# branch.head main", "# branch.upstream origin/main", "# branch.ab +12 -3"
        , "1 .M N... 100644 100644 100644 h1 h1 with space  and more", "u UU N... 100644 100644 100644 100644 h1 h2 h3 con flict"
        , "? new\nline", "? nest/" ])
        @?= Right (Status "c1" (Just (Distance 12 3))
              (Map.fromList [("with space  and more", StatusEntry '.' 'M' False "100644")]) ["con flict"] ["new\nline", "nest/"])
  , testCase "a status record of an unknown kind is an error" $
      assertBool "accepted" (isLeft (parseStatus (records ["# branch.oid c1", "2 R. N... rest"])))
  , testCase "changes with counts, a path that looks like a record included" $
      parseChanges (records
        [ ":100644 100644 h1 0000 M", ":odd\tname", ":000000 120000 0000 0000 A", "link", "3\t0\t:odd\tname", "-\t-\tlink" ])
        @?= Right ( [TreeChange "100644" "100644" "h1" ":odd\tname", TreeChange "000000" "120000" "0000" "link"]
                  , Map.fromList [(":odd\tname", Lines), ("link", BinaryContent)] )
  , testCase "a change record that is cut off is an error" $
      assertBool "accepted" (isLeft (parseChanges ":100644 100644 h1 0000 M\0"))
  , testCase "configuration" $
      parseConfig (records ["push.recursesubmodules\ncheck", "submodule.recurse", "x.y\na\nb"])
        @?= [("push.recursesubmodules", Just "check"), ("submodule.recurse", Nothing), ("x.y", Just "a\nb")]
  , testCase "a quoted path is one line and reversible" $
      quotedPath "a \"b\"\\\n\xff" @?= "\"a \\042b\\042\\134\\012\\377\""
  ]
  where
    records = B.concat . map (<> "\0")
    isLeft = either (const True) (const False)

nameTests :: TestTree
nameTests = testGroup "names on the screen"
  [ testCase "ordinary names stay as they are" $ do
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
  ]
