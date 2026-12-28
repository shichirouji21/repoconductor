{-# LANGUAGE OverloadedStrings #-}

module DashboardTests (dashboardTests) where

import Capture (Captured(..), CommandResult(..), InputStatus(..), LineSample(..), Stream(..), StreamEnd(..))
import Dashboard
import JournalTests (journalTests)
import Control.Monad (forM_)
import qualified Data.ByteString as B
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Publish.Model (Decision(..), Outcome(..))
import Publish.Text (Charset(..))
import System.Exit (ExitCode(..))
import Test.Tasty
import Test.Tasty.HUnit

dashboardTests :: TestTree
dashboardTests = testGroup "dashboard decisions"
  [ journalTests
  , testCase "action keys construct distinct choices" $
      map actionSelection "fpsclmx" @?=
        [ Chosen (Run Fetch), Chosen (Run Pull), EnterBranch, Chosen CommitAndPush
        , Chosen (Run Lazygit), EnterManual, Chosen NoWork ]
  , testCase "manual collisions preserve each original line" $ do
      let lines' =
            [ "git switch -c feature-x", " git switch -c feature-x", "git switch topic", "git switch topic "
            , "git switch \"topic\"", "git switch topic && touch CHAINED", "git commit-and-push msg", "git fetch --all"
            , "tag add X", "tag clear", "update", "lazygit", "git switch main && touch marker"
            , "git commit-and-push text", "tag remove X", "./sync.sh", " " ]
      map manualChoice lines' @?= map (Run . Manual) lines'
      manualChoice "" @?= NoWork
  , testCase "startup, tag edits, and actions refresh only the chosen scope" $ do
      let selected = ["one", "two"]
          tasks =
            [ (startupChoice True, selected), (startupChoice False, [])
            , (Update, selected), (Run Fetch, selected), (Run Pull, selected)
            , (Run (Switch "-Ctopic"), selected), (Run Lazygit, selected)
            , (manualChoice "./sync.sh", selected), (manualChoice "", [])
            , (EditTags (AddTag "github"), []), (EditTags (RemoveTag "git"), []), (EditTags ClearTags, []) ]
          scanned = ["one", "three", "two"]
          measuresAll = (`elem` [startupChoice True, Update])
      forM_ tasks $ \(choice, expected) ->
        refreshTargets choice scanned selected Nothing @?= if measuresAll choice then scanned else expected
      forM_ tasks $ \(choice, _) ->
        refreshTargets choice scanned [] Nothing @?= if measuresAll choice then scanned else []
  , testCase "publication refresh comes from confirmation only" $ do
      refreshTargets CommitAndPush ["hidden", "now visible"] ["now visible"] Nothing @?= []
      refreshTargets CommitAndPush ["hidden", "now visible"] ["now visible"] (Just ["preview candidate"]) @?= ["preview candidate"]
  , testCase "switch operands cannot become options or shell programs" $ do
      switchArguments "-Cexisting" @?= ["switch", "--", "-Cexisting"]
      switchArguments "main && touch marker" @?= ["switch", "--", "main && touch marker"]
  , testCase "action and refresh outcomes compose in all four combinations" $ do
      let check actionFailed refreshFailed = do
            let action = if actionFailed then failedAction else cleanAction
                refresh = if refreshFailed then Just failedRefresh else Nothing
                combined = recordStatus (onAlpha refresh) (recordActions (onAlpha (Just action)) emptyResults)
            (resultAt alpha combined == Failed) @?= (actionFailed || refreshFailed)
            let expected = case (actionFailed, refreshFailed) of
                  (False, True) -> [failedRefresh, cleanAction]
                  (_, True) -> [action, failedRefresh]
                  (_, False) -> [action]
            map (latestReport . snd) (reports combined) @?= expected
      sequence_ [check a s | a <- [False, True], s <- [False, True]]
  , testCase "refresh only clears its own failure and later action replaces an earlier failure" $ do
      let bothFailed = recordStatus (onAlpha (Just failedRefresh)) (recordActions (onAlpha (Just failedAction)) emptyResults)
          refreshed = recordStatus (onAlpha Nothing) bothFailed
      reports (recordStatus (onAlpha Nothing) refreshed) @?= [(alpha, Recent False failedAction)]
      resultAt alpha (recordActions (onAlpha (Just cleanAction)) bothFailed) @?= Failed
      reports (recordActions (onAlpha (Just cleanAction)) refreshed) @?= [(alpha, Recent False cleanAction)]
  , testCase "unrelated targets and no work preserve a failure even at a hidden path" $ do
      let known = recordActions (onAlpha (Just failedAction)) emptyResults
          other = recordActions (Map.singleton "elsewhere/alpha" (Just cleanAction)) known
      recordActions Map.empty known @?= known
      recordStatus Map.empty known @?= known
      reports other @?= [(alpha, Recent True failedAction), ("elsewhere/alpha", Recent False cleanAction)]
      reports (recordActions (Map.singleton "third/alpha" (Just cleanAction)) other) @?=
        [(alpha, Recent True failedAction), ("third/alpha", Recent False cleanAction)]
  , testCase "publication attempts replace actions while preview-only candidates and status coexist" $ do
      let known = recordStatus (onAlpha (Just failedRefresh)) (recordActions (onAlpha (Just failedAction)) emptyResults)
          refused = Report "Commit & Push" Failed ["changed since the preview"] [] [operationCause "changed since the preview"] [] []
      publicationResult (AsPreviewed (NothingToDo 0 [])) @?= Nothing
      publicationResult (ChangedSince []) @?= Just False
      publicationResult (Published Nothing 1) @?= Just True
      reports (recordActions (onAlpha Nothing) known) @?=
        [(alpha, Recent True failedAction), (alpha, Recent False failedRefresh)]
      reports (recordActions (onAlpha (Just refused)) known) @?=
        [(alpha, Recent False refused), (alpha, Recent False failedRefresh)]
  , testCase "reports keep stream labels, escape raw bytes, and disclose both limits" $ do
      let out = Stream ["fetch noise\n", "\ESC[2J\255\n"] [LineSample 12 "CONFLICT (content): in file" False False True Nothing] True PipeStillOpen (8192, True) True
          err = Stream ["stderr witness\n"] [] False Complete (0, True) True
          report = commandReport Utf8 "Pull" (Exited (ExitFailure 9) (Captured out err Nothing NoFeed))
      summary report @?=
        [ "Exited with status 9", "stdout | CONFLICT (content): in file", "stdout | output truncated"
        , "stdout | capture incomplete: pipe still open after exit", "stderr | stderr witness" ]
      take 1 (rankCauses (explanations report)) @?= [Cause StdoutCause ConflictDiagnostic "CONFLICT (content): in file"]
      assertBool "the other lines remain eligible" $
        all (`elem` explanations report)
          [Cause StdoutCause InitialLine "fetch noise", Cause StderrCause FinalLine "stderr witness"]
      captureWarnings report @?= ["stdout | output truncated", "stdout | capture incomplete: pipe still open after exit"]
      assertBool "the program cannot clear the screen with a diagnostic" $
        "stdout | \\x1b[2J\\xff" `elem` detail report && not (any (isInfixOf "\ESC") (detail report))
      map (resultState . commandReport Utf8 "Manual")
        [ LaunchFailed "missing", Exited (ExitFailure 7) emptyCapture
        , Exited (ExitFailure (-15)) emptyCapture
        , Exited ExitSuccess (Captured (out { streamTruncated = False }) err Nothing NoFeed)
        , Exited ExitSuccess (Captured (out { streamEnd = Complete }) err Nothing NoFeed)
        , Exited ExitSuccess emptyCapture ] @?= [Failed, Failed, Failed, SucceededWithWarning, Succeeded, Succeeded]
  , testCase "successful action warnings coexist with failed status and survive its recovery" $ do
      let output = Captured blank (blank { streamEnd = PipeStillOpen }) Nothing NoFeed
          warning = commandReport Utf8 "Manual" (Exited ExitSuccess output)
          warned = recordActions (onAlpha (Just warning)) emptyResults
          both = recordStatus (onAlpha (Just failedRefresh)) warned
          recovered = recordStatus (onAlpha Nothing) both
      resultAt alpha warned @?= SucceededWithWarning
      resultAt alpha both @?= Failed
      resultAt alpha recovered @?= SucceededWithWarning
      reports both @?= [(alpha, Recent False failedRefresh), (alpha, Recent False warning)]
      lookup alpha (reports (recordActions (Map.singleton "elsewhere" (Just cleanAction)) warned)) @?=
        Just (Recent True warning)
      resultAt alpha (recordActions (onAlpha (Just cleanAction)) recovered) @?= Succeeded
  , testCase "ranking can find a real interior diagnostic among longer progress" $ do
      let longer = "loading application resources and repository preferences before continuing with additional checks"
          reason = "cat: settings: No such file or directory"
          stdoutStream = Stream [B.concat [longer, "\n", reason, "\nchecking again\n"]] [] False Complete (0, True) True
          stdoutReport = commandReport Utf8 "Manual" (Exited (ExitFailure 1) (Captured stdoutStream blank Nothing NoFeed))
          specific = "fatal: missing fixture remote is not a git repository"
          gitStream = Stream ["fatal: Could not read from remote repository.\n", specific <> "\n"]
            [LineSample 0 "fatal: Could not read from remote repository." False False True Nothing, LineSample 4096 specific False False True Nothing] True Complete (4096, True) True
          gitReport = commandReport Utf8 "Fetch" (Exited (ExitFailure 128) (Captured blank gitStream Nothing NoFeed))
      take 1 (rankCauses (explanations stdoutReport))
        @?= [Cause StdoutCause DiagnosticForm "cat: settings: No such file or directory"]
      take 1 (rankCauses (explanations gitReport))
        @?= [Cause StderrCause Salient "fatal: missing fixture remote is not a git repository"]
      take 1 (rankCauses [Cause StderrCause Salient "error: merge failed",
        Cause StdoutCause ConflictDiagnostic "CONFLICT (content): in file"])
        @?= [Cause StdoutCause ConflictDiagnostic "CONFLICT (content): in file"]
  , testCase "factored contexts preserve distinct numeric payloads" $ do
      let cause = Cause StderrCause DiagnosticForm
          ranked = rankCauses [cause "sync: phase 1: status 11", cause "sync: phase 2: status 12",
                                cause "sync: phase 3: status 12"]
      map causeText ranked @?= ["status 11 (sync phase 1)", "status 12 (3)"]
  , testCase "compact diagnostic cues use word boundaries and rank below known facts" $ do
      let cause = Cause StderrCause DiagnosticForm
          actual = cause "sync: phase 1: error: could not read state"
          later = map cause ["sync: phase 2: closing state", "sync: phase 3: errorless checks",
                             "sync: phase 4: permission deniedness", "sync: phase 5: saving state"]
          gitConflict = Cause StdoutCause ConflictDiagnostic "CONFLICT (content): in file"
          fact = operationCause "Commit failed; the index may contain some staged paths"
          evidence = actual : later ++ [actual]
      map causeText (take 1 (rankCauses evidence)) @?= ["error: could not read state (sync phase 1)"]
      take 2 (rankCauses (evidence ++ [gitConflict, fact])) @?= [fact, gitConflict]
  ]
  where
    alpha = "left/alpha"
    onAlpha = Map.singleton alpha
    failedAction = Report "Pull" Failed ["conflict"] [] [operationCause "conflict"] [] []
    cleanAction = Report "Pull" Succeeded [] [] [] [] []
    failedRefresh = Report "Status" Failed ["Git did not start"] [] [operationCause "Git did not start"] [] []
    blank = Stream [] [] False Complete (0, True) False
    emptyCapture = Captured blank blank Nothing NoFeed
