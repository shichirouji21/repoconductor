{-# LANGUAGE OverloadedStrings #-}

module JournalTests (journalTests) where

import Capture
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as B
import Data.List (isInfixOf, isPrefixOf)
import qualified Dashboard as D
import qualified Journal as J
import Navigation
import Publish.Text (Charset(Utf8))
import System.Exit (ExitCode(..))
import Test.Tasty
import Test.Tasty.HUnit

payload :: B.ByteString -> Stream
payload bytes = Stream [bytes | not (B.null bytes)] [] False Complete (0,True) (not (B.null bytes))

work :: ExitCode -> Stream -> Stream -> J.Work
work code out err = J.Work (Just 12345678) (J.Observed (Exited code (Captured out err Nothing NoFeed))) Nothing

record :: String -> [J.Work] -> J.History -> J.History
record text results = fst . J.record (J.command text) (zip (map show [1::Int ..]) results)

display :: J.History -> [String]
display = J.render maxBound Utf8 (\name -> "[#" ++ name ++ "]")

journalTests :: TestTree
journalTests = testGroup "Journal retention"
  [ testCase "switching views resets pages and the same key returns" $ do
      forM_ [Overview, Details 2, Journal 3] $ \view -> do
        navigate view 'd' @?= Just (if view == Details 2 then Overview else Details 1)
        navigate view 'j' @?= Just (if view == Journal 3 then Overview else Journal 1)
        map (navigate view) "DJfautq" @?= replicate 7 Nothing
      navigate (Journal 1) 'p' @?= Just (Journal 1)
      navigate (Details 4) 'n' @?= Just (Details 5)
      navigate Overview 'p' @?= Nothing
  , testCase "a page reserves control rows and the final newline at each size" $ do
      forM_ [8,12,24,30,44,50,59,80,120] $ \width ->
        forM_ [3,5,7,10,12,40] $ \height -> do
          let content = concatMap (wrap width) (replicate 25 "long line with spaces here")
              (view,_,frame) = pageFrame width (height - 1) (Journal 10000) Nothing content
          assertBool (show (width,height,frame)) (screenRows width frame < height)
          case view of
            Journal n -> assertBool (show n) (n > 0 && n <= length content)
            _ -> assertFailure "changed view"
          unless (width < 44 || height < 10) $ do
            assertBool (show frame) (last content `elem` frame)
            assertBool (show frame) (all (`isInfixOf` unlines frame) ["(D)etails","(J)ournal","(Q)uit"])
  , testCase "compact pages and resized counts agree with fresh layouts in both views" $ do
      let body width = concatMap (wrap width) [show n ++ replicate 30 'x' | n <- [1..13::Int]]
          render width height view count = pageFrame width (height - 1) view count (body width)
          visible (shown,_,frame) = (shown,frame)
      forM_ [Details,Journal] $ \view -> do
        let (_,previous,_) = render 24 8 (view 1) Nothing
        forM_ [(24,8),(23,8),(24,7),(24,4),(40,8),(120,35)] $ \(width,height) -> do
          let layout = render width height
              (_,count,_) = layout (view 1) Nothing
          forM_ [1,2,7,1000] $ \i -> do
            let fresh@(_,frame) = visible (layout (view i) Nothing)
            visible (layout (view i) count) @?= fresh
            visible (layout (view i) previous) @?= fresh
            assertBool (show frame) (screenRows width frame < height)
            when (width == 24 && height == 8) $ do
              assertBool (show frame) ("n/p" `isInfixOf` unlines frame && any (elem 'x') frame)
              assertBool (show frame) (all (`isInfixOf` unwords frame) ["(F)","(A)","(U)","(T)","(D)","(J)","(Q)"])
            when (height == 4) (take 1 frame @?= ["Resize"])
  , testCase "a page turn uses the count without forcing later output and resize invalidates it" $ do
      let body = map show [1..100::Int]
          (_,count,_) = pageFrame 80 14 (Journal 1) Nothing body
          (next,_,visible) = pageFrame 80 14 (Journal 2) count (take 20 body ++ error "rescanned later pages")
          (resized,_,allLines) = pageFrame 80 130 (Journal 2) count body
      next @?= Journal 2
      assertBool "wrong page" ("8" `elem` visible && "14" `elem` visible)
      resized @?= Journal 1
      assertBool "wrong size" (all (`elem` allLines) body)
  , testCase "the command limit counts bytes, preserves spaces and escapes partial UTF-8" $ do
      let run text = record text [work ExitSuccess (payload "") (payload "")] J.empty
          exact = run (replicate 2048 'é')
          split = run (replicate 4095 'x' ++ "ésecret")
      map J.sizes [exact,split] @?= replicate 2 [(4096,[0,0])]
      assertBool "exact command marked short" (not (any (isInfixOf "shortened") (display exact)))
      assertBool "lost fragment or suffix leaked" (any (isInfixOf "\\xc3") (display split)
        && any (isInfixOf "shortened") (display split) && not (any (isInfixOf "secret") (display split)))
      assertBool "trimmed or unsafe command" (any (isInfixOf "\"  x\\x1b\\n \"") (display (run "  x\ESC\n ")))
  , testCase "small streams return slack and ties follow stream order" $ do
      J.allocate 0 [0,5,4] @?= [0,0,0]
      J.allocate 13 [0,1,7,9,10,2] @?= [0,1,4,3,3,2]
      J.allocate 8 [3,0,5] @?= [3,0,5]
      J.allocate 2 [3,4,5,6] @?= [1,1,0,0]
  , testCase "at and one byte over 4 MiB across 171 targets" $ do
      let full = payload (B.replicate 12288 120)
          pair = work ExitSuccess full full
          make n = record "test" (replicate 170 pair ++ [work ExitSuccess full (payload (B.replicate n 121))]) J.empty
      J.sizes (make 4096) @?= [(4,replicate 341 12288 ++ [4096])]
      J.sizes (make 4097) @?= [(4,replicate 340 12288 ++ [12287,4097])]
  , testCase "repeated eviction bounds every invocation and never drops a target" $ do
      let many = replicate 1024 (work ExitSuccess (payload (B.replicate 12288 65)) (payload (B.replicate 12288 66)))
          latest = foldl' (\prior n -> record (replicate n 'c') many prior) J.empty [1..8]
      J.sizes latest @?= [(n,replicate 2048 2048) | n <- [8,7,6]]
      let first = takeWhile (not . isPrefixOf "[#2]") (display latest)
      assertBool "lost omission" (any (isInfixOf "output omitted by Journal limit") first)
      assertBool "lost eviction" (any (isInfixOf "5 older") first)
  , testCase "overlapping samples keep gaps and are not extra complete occurrences" $ do
      let front = "error: repeated\nerror: repeated\n"
          tailBytes = "last\n"
          sample at text = LineSample at text False False True Nothing
          out = Stream [front,tailBytes] [sample 0 "error: repeated", sample 128 "fatal: middle"]
                       True Complete (512,True) True
          history = record "show" [work ExitSuccess out (payload "")] J.empty
          lines' = display history
      J.sizes history @?= [(4,[B.length front + B.length tailBytes + 13,0])]
      length (filter (isInfixOf "error: repeated") lines') @?= 2
      filter (isPrefixOf "  stdout ") lines' @?=
        ["  stdout | error: repeated","  stdout | error: repeated","  stdout ! output omitted between retained portions",
         "  stdout ! sample at byte 128 (may overlap retained portions)","  stdout | fatal: middle",
         "  stdout ! end of sample","  stdout | last","  stdout ! output truncated"]
  , testCase "real sample omissions and literal gaps stay distinct on both streams" $ do
      let literal = " [line middle omitted] "
          bytes = B.replicate 256 97 <> literal <> "tail"
          sample at gap = LineSample at bytes gap False True Nothing
          output = Stream ["head\n","end\n"] [sample 8 False, sample 800 True] True PipeStillOpen (4096,True) True
          history = record "show" [work ExitSuccess output output] J.empty
      J.sizes history @?= [(4,replicate 2 (9 + 2 * B.length bytes))]
      forM_ ["  stdout ","  stderr "] $ \label -> do
        let fragments = map (drop (length label)) (filter (isPrefixOf label) (display history))
        fragments @?= ["| head","! output omitted between retained portions",
                      "! sample at byte 8 (may overlap retained portions)",
                      "| " ++ replicate 256 'a' ++ " [line middle omitted] tail","! end of sample",
                      "! sample at byte 800 (may overlap retained portions)",
                      "| " ++ replicate 256 'a',"! [line middle omitted]","| tail","! end of sample",
                      "| end","! output truncated","! capture incomplete: pipe still open after exit"]
  , testCase "wrapped warnings keep the stream and annotation on every row" $ do
      let out = (payload "") { streamEnd = PipeStillOpen }
          history = record "show" [work ExitSuccess out out] J.empty
      forM_ [(8,"o","e"),(24,"  stdout ","  stderr "),(50,"  stdout ","  stderr ")] $ \(width,left,right) ->
        forM_ [left,right] $ \prefix -> do
          let rows = filter (isPrefixOf (prefix ++ "!")) (J.render width Utf8 id history)
              lead = prefix ++ "! "
              more = prefix ++ "!+"
          map (take (length lead)) rows @?= lead : replicate (length rows - 1) more
          concatMap (drop (length lead)) rows @?= "capture incomplete: pipe still open after exit"
          assertBool (show rows) (length rows > 1 && all ((<= width) . length) rows)
  , testCase "a Journal cut never exposes a partial synthetic sample marker" $ do
      let gap = " [line middle omitted] "
          sample = LineSample 4096 (B.replicate 256 97 <> gap <> "tail") True False True Nothing
          out = Stream [B.replicate 4096 120,B.replicate 8192 121] [sample] True Complete (16384,False) True
          full = payload (B.replicate 12288 113)
      forM_ [-1,0,1,B.length gap - 1,B.length gap,B.length gap + 1] $ \cut -> do
        -- Fill the invocation so the first two channels each get exactly cap.
        let cap = 4096 + 256 + cut
            (channels,spare) = J.streamLimit `divMod` cap
            extra = payload (B.replicate spare 122)
            others = replicate (channels - 2) full ++ [extra,payload ""]
            pairs (a:b:rest) = work ExitSuccess a b : pairs rest
            pairs _ = []
            history = record "show" (work ExitSuccess out out : pairs others) J.empty
            first = takeWhile (/= "[#2]") (display history)
        J.sizes history @?= [(4,replicate channels cap ++ [spare] ++ [0 | even channels])]
        forM_ ["  stdout ","  stderr "] $ \label -> do
          let fragments = map (drop (length label)) (filter (isPrefixOf label) first)
          filter (isPrefixOf "| ") fragments @?=
            ["| " ++ replicate 4096 'x',"| " ++ replicate (min 256 (256 + cut)) 'a'] ++ ["| t" | cut > B.length gap]
          assertBool (show cut) ("! output omitted by Journal limit" `elem` fragments)
  , testCase "success with incomplete capture shows state alone outside the Journal" $ do
      let left = (payload "PRIVATE-L") { streamEnd = PipeStillOpen }
          right = (payload "PRIVATE-R") { streamEnd = ReadFailed "unreadable" }
          success = work ExitSuccess left right
          failed = J.report Utf8 (work (ExitFailure 9) left right)
          summary = J.report Utf8 success
          journal = unlines (display (record "script" [success] J.empty))
      D.resultState summary @?= D.SucceededWithWarning
      assertBool "leaked output" (not ("PRIVATE" `isInfixOf` show summary))
      forM_ [("stdout","pipe still open after exit"),("stderr","unreadable")] $ \(label,why) -> do
        let warning separator = label ++ separator ++ "capture incomplete: " ++ why
        assertBool label (warning " | " `isInfixOf` show summary && warning " ! " `isInfixOf` journal)
      forM_ ["PRIVATE-L","PRIVATE-R"] $ \line ->
        assertBool line (line `isInfixOf` show failed && line `isInfixOf` journal)
  , testCase "unstarted, interrupted and unknown work never invent an exit or duration" $ do
      let outcomes = [J.Unstarted, J.Interrupted, J.Unknown "worker", J.Refused "changed", J.Observed (LaunchFailed "missing")]
          history = record "x" [J.Work Nothing outcome Nothing | outcome <- outcomes] J.empty
          rendered = unlines (display history)
      forM_ ["Not started","Interrupted","Outcome unknown","Refused","Could not start"] $ \line ->
        assertBool line (line `isInfixOf` rendered)
      forM_ ["Exited"," ms","stdout |","stderr |"] $ \line -> assertBool line (not (line `isInfixOf` rendered))
  , testCase "fatal settlement retains a known exit and its independent custody warning" $ do
      let J.Work duration result _ = work (ExitFailure 37) (payload "known") (payload "")
          lost = J.Work duration result (Just "lost custody")
          journal = unlines (display (record "x" [lost] J.empty))
          failed = J.report Utf8 lost
      D.resultState failed @?= D.Failed
      forM_ ["Exited with status 37","lost custody","stdout | known"] $ \line ->
        assertBool line (line `isInfixOf` journal && line `isInfixOf` show failed)
      assertBool "elapsed milliseconds" ("12 ms" `isInfixOf` journal)
      let unknown = J.report Utf8 (J.Work Nothing (J.Unknown "unconfirmed") (Just "lost custody"))
      assertBool "lost uncertainty in the fatal report"
        (all (`isInfixOf` unlines (D.detail unknown)) ["Outcome unknown", "lost custody"])
  ]
