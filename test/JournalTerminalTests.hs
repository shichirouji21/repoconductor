{-# LANGUAGE OverloadedStrings #-}

module JournalTerminalTests (journalTerminalTests) where

import Control.Exception (bracket_)
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Sandbox
import System.Directory (doesPathExist, renameDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink, removeLink)
import Terminal
import TerminalTests (clearFilters, filterBy, linesOfDetails, linesOfJournal, manualByMenu,
                      menu, promptBy, refreshes, rowOf, settled, withProductWindow)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

journalTerminalTests :: TestTree
journalTerminalTests = testGroup "Manual Journal"
  [ testCase "literal stream markers differ from empty output on both channels" literals
  , testCase "wrapped payload cannot present an empty stream annotation" wrapped
  , testCase "reverse finishes keep duplicate names and separate streams in scan order" (reverseFinish False)
  , testCase "debug keeps successful streams in the Journal through a filter change" (reverseFinish True)
  , testCase "eviction keeps hidden failures until a successful replacement" eviction
  , testCase "cancellation and empty selection spend no invocation or refresh" cancelled
  , testCase "ordinary truncation preserves both ends without a capture failure" truncated
  , testCase "a refusal and a signal keep separate outcomes after status recovers" refused
  , testCase "a missing working directory records launch failure without output" missing
  ]

-- Only inspect settled screens or the contents of the pages. A command in
-- the transcript can be the echo of the input or the command in the Journal.
pages :: ByteString -> (Terminal -> IO [ByteString]) -> Terminal -> IO ByteString
pages key collect t = do
  body <- B.concat <$> collect t
  send t key >> menu t
  return body

journal, details :: Terminal -> IO ByteString
journal = pages "j" linesOfJournal
details = pages "d" linesOfDetails

quit :: Terminal -> Assertion
quit t = send t "q" >> waitExit t >>= (@?= ExitSuccess)

contains, excludes :: [ByteString] -> ByteString -> Assertion
contains expected text = forM_ expected $ \word ->
  assertBool ("missing " ++ show word ++ " in " ++ C.unpack text) (B.isInfixOf word text)
excludes forbidden text = forM_ forbidden $ \word ->
  assertBool ("unexpected " ++ show word ++ " in " ++ C.unpack text) (not (B.isInfixOf word text))

-- Split at actual headings so that a neighbouring entry cannot supply
-- an outcome, a path or a stream on behalf of this one.
divide :: ByteString -> ByteString -> IO (ByteString, ByteString)
divide heading text = case B.breakSubstring heading text of
  (_, "") -> assertFailure ("missing " ++ show heading ++ " in " ++ C.unpack text)
  (prefix, rest) -> return (prefix, B.drop (B.length heading) rest)

reverseFinish :: Bool -> Assertion
reverseFinish debug = withSandbox $ \box -> do
  [a,b,c] <- mapM (fmap repoPath . newRepo box) ["a/project","between","c/project"]
  let marker = "pwd >> \"$HOME/ran\""
      hidden = ["left-line", "left-middle", "left-error", "right-middle"]
      height = if debug then 17 else 40
      width = if debug then 82 else 180
  write a "report" $ C.unlines
    [ "hold-manual || exit 97", marker
    , "printf 'left-line\\nleft-middle\\nleft-line\\n'"
    , "printf 'left-error\\377\\033[2J\\n' >&2" ]
  write b "report" $ C.unlines [marker, "echo between-only"]
  write c "report" $ C.unlines
    [ marker, "printf 'right-bulk\\nright-middle\\nright-bulk\\n'"
    , "echo 'fatal: right-failed' >&2", "exit 37" ]
  forgetCalls box
  withProductWindow height width box (["--jobs","2","--no-startup-refresh"] ++ ["--debug" | debug]) $ \t -> do
    menu t
    filterBy t "n" "project"
    promptBy t [("a","(M)anual"),("m","Command:")]
    bracket_ (holdCommand box "manual") (releaseCommand box "manual") $ do
      send t "sh report\r"
      waitHeld box "manual" 1 >>= (@?= [a])
      -- No startup refresh. The only possible error on this busy frame
      -- is the last job finishing while the first one is still blocked.
      waitForAll t ["Running","run","err"]
      busy <- screen t
      let row n job line = take 2 (C.words line) == [n,"project"] && job `elem` C.words line
      assertBool (C.unpack busy) (any (row "1" "run") (C.lines busy) && any (row "3" "err") (C.lines busy))
      stillHeld box "manual"
    menu t
    endedByRelease box "manual"
    settled t ["Manual #1","1 succeeded","1 problem","Manual | err","right-failed"]
    screen t >>= excludes hidden
    refreshes box >>= (@?= [a,c])
    clearFilters t
    filterBy t "n" "between"
    manualByMenu t "sh report"
    settled t ["Manual #2","1 succeeded"]
    screen t >>= excludes ("between-only" : hidden)
    refreshes box >>= (@?= [a,b,c])
    forgetCalls box
    expanded <- details t
    contains ["stdout | right-bulk", "stdout | right-middle", "stderr | fatal: right-failed", "Exited with status 37"] expanded
    excludes ["left-line","left-error","between-only"] expanded
    history <- journal t
    (_,newest) <- divide "Manual #2" history
    (second,first) <- divide "Manual #1" newest
    contains ["sh report","[#2]",C.pack b,"stdout | between-only","ms"] second
    excludes ["[#1]","[#3]","right-failed","left-line"] second
    excludes ["[#2]","between-only"] first
    (command,targets) <- divide "[#1]" first
    contains ["sh report"] command
    (left,right) <- divide "[#3]" targets
    contains [C.pack a, "ms", "stderr | left-error\\xff\\x1b[2J"] left
    (_,repeated) <- divide "stdout | left-line" left
    (_,finalLine) <- divide "stdout | left-middle" repeated
    contains ["stdout | left-line"] finalLine
    excludes [C.pack c,"right-","Exited with status 37"] left
    contains [C.pack c,"ms","stdout | right-bulk","stdout | right-middle",
              "stderr | fatal: right-failed","Exited with status 37"] right
    excludes [C.pack a,"left-"] right
    recordedCalls box >>= (@?= [])
    lines <$> readFile (home box </> "ran") >>= (@?= [c,a,b])
    quit t

eviction :: Assertion
eviction = withSandbox $ \box -> do
  a <- repoPath <$> newRepo box "alpha"
  b <- repoPath <$> newRepo box "beta"
  write a "first" "echo first-stdout; echo 'fatal: old-diagnostic' >&2; exit 37\n"
  write (home box) "emit" "echo \"$1\" >> \"$HOME/ran\"; echo payload-\"$1\"\n"
  forgetCalls box
  withProductWindow 28 135 box ["--debug","--no-startup-refresh"] $ \t -> do
    let emit number = manualByMenu t ("sh \"$HOME/emit\" " <> number)
    menu t
    filterBy t "n" "alpha"
    manualByMenu t "sh first"
    settled t ["Manual #1","alpha | Manual | err","old-diagnostic"]
    clearFilters t
    filterBy t "n" "beta"
    mapM_ emit ["2","3"]
    full <- journal t
    contains ["Manual #1","sh first",C.pack a,"stdout | first-stdout","stderr | fatal: old-diagnostic",
              "Manual #2","stdout | payload-2","Manual #3","stdout | payload-3"] full
    emit "4"
    settled t ["Manual #4","1 succeeded","old-diagnostic"]
    screen t >>= excludes ["payload-"]
    retained <- journal t
    contains ["evicted"] retained
    excludes ["first-stdout","old-diagnostic","sh first",C.pack a] retained
    (_,four) <- divide "Manual #4" retained
    (latest,three) <- divide "Manual #3" four
    (previous,oldest) <- divide "Manual #2" three
    forM_ [("4",latest),("3",previous),("2",oldest)] $ \(n,section) -> do
      contains ["[#2]",C.pack b,"stdout | payload-" <> n] section
      excludes ["stdout | payload-" <> other | other <- ["2","3","4"], other /= n] section
    surviving <- details t
    contains ["[#1]","alpha | Manual (earlier) | err","stdout | first-stdout",
              "stderr | fatal: old-diagnostic","Exited with status 37"] surviving
    excludes ["payload-"] surviving
    clearFilters t
    filterBy t "n" "alpha"
    rowOf t "alpha" >>= assertBool "lost the earlier error mark" . elem "err"
    emit "5"
    settled t ["Manual #5","1 succeeded"]
    rowOf t "alpha" >>= assertBool "success did not clear the error" . notElem "err"
    let gone = ["first-stdout","old-diagnostic","Exited with status 37","payload-"]
    screen t >>= excludes gone
    details t >>= excludes gone
    journal t >>= contains ["Manual #5","[#1]",C.pack a,"stdout | payload-5"]
    lines <$> readFile (home box </> "ran") >>= (@?= ["2","3","4","5"])
    refreshes box >>= (@?= [a,a,b,b,b])
    quit t

cancelled :: Assertion
cancelled = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "only"
  let marker = home box </> "ran"
      command = "pwd >> \"$HOME/ran\""
  forgetCalls box
  withProductWindow 22 120 box ["--no-startup-refresh"] $ \t -> do
    menu t
    manualByMenu t ""
    settled t ["Manual cancelled"]
    filterBy t "n" "absent"
    manualByMenu t command
    settled t ["No repositories"]
    doesPathExist marker >>= (@?= False)
    journal t >>= excludes ["Manual #1",C.pack path,command]
    recordedCalls box >>= (@?= [])
    clearFilters t
    manualByMenu t command
    settled t ["Manual #1","1 succeeded"]
    manualByMenu t ""
    kept <- journal t
    contains ["Manual #1",C.pack path,"pwd >>"] kept
    excludes ["Manual #2"] kept
    refreshes box >>= (@?= [path])
    readFile marker >>= (@?= path ++ "\n")
    quit t

truncated :: Assertion
truncated = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "noisy"
  write path "noise" $ C.unlines
    [ "echo start-of-payload", "head -c 20000 /dev/zero | tr '\\000' '.'"
    , "printf '\\nend-of-payload\\n'", "echo other-stream >&2" ]
  withProductWindow 50 160 box ["--debug","--no-startup-refresh"] $ \t -> do
    menu t
    manualByMenu t "sh noise"
    settled t ["Manual #1","1 succeeded"]
    let payload = ["start-of-payload","end-of-payload","other-stream",B.replicate 30 46]
    screen t >>= excludes ("capture incomplete" : payload)
    row <- rowOf t "noisy"
    assertBool (show row) (all (`notElem` row) ["warn","err"])
    details t >>= excludes payload
    history <- journal t
    contains ["stdout | start-of-payload","stdout ! output omitted between retained portions",
              "stdout | end-of-payload","stdout ! output truncated","stderr | other-stream"] history
    excludes ["capture incomplete"] history
    quit t

refused :: Assertion
refused = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "one"
  let rule = sandboxRoot box </> "PRIVATE-future"
      marker = home box </> "ran"
  write (home box) ".config/repoconductor/config.toml"
    (C.pack ("[discovery]\nignored_paths = ['" ++ rule ++ "']\n"))
  forgetCalls box
  withProductWindow 30 135 box ["--no-startup-refresh"] $ \t -> do
    menu t
    createSymbolicLink path rule
    manualByMenu t "pwd >> \"$HOME/ran\""
    settled t ["Manual #1","1 problem","discovery exclusions","Status location | err"]
    doesPathExist marker >>= (@?= False)
    refreshes box >>= (@?= [])
    removeLink rule
    send t "u" >> menu t
    settled t ["Manual | err","discovery exclusions"]
    screen t >>= excludes ["Status location | err","Status | err"]
    manualByMenu t "kill -TERM $$"
    settled t ["Manual #2","1 problem","Terminated by signal 15"]
    history <- journal t
    (_,both) <- divide "Manual #2" history
    (signal,blocked) <- divide "Manual #1" both
    contains ["[#1]",C.pack path,"kill -TERM $$","Terminated by signal 15"] signal
    excludes ["discovery exclusions"] signal
    contains ["[#1]",C.pack path,"pwd >>","discovery exclusions"] blocked
    excludes ["Terminated by signal","stdout |","stderr |","PRIVATE-future"] blocked
    refreshes box >>= (@?= [path,path])
    doesPathExist marker >>= (@?= False)
    quit t

missing :: Assertion
missing = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "lost"
  let saved = sandboxRoot box </> "moved"
      marker = home box </> "ran"
      command = "pwd >> \"$HOME/ran\""
  withProductWindow 28 135 box ["--no-startup-refresh"] $ \t -> do
    menu t
    renameDirectory path saved
    manualByMenu t command
    settled t ["Manual #1","1 problem","Could not start"]
    history <- journal t
    contains ["Manual #1","[#1]",C.pack path,"Could not start"] history
    excludes ["stdout |","stderr |","Exited with status","Terminated by signal"] history
    doesPathExist marker >>= (@?= False)
    renameDirectory saved path
    manualByMenu t command
    settled t ["Manual #2","1 succeeded"]
    readFile marker >>= (@?= path ++ "\n")
    quit t

literals :: Assertion
literals = withSandbox $ \box -> do
  _ <- newRepo box "literal"
  _ <- newRepo box "silent"
  let markers = ["(empty)","output truncated","output omitted between retained portions",
                 "capture incomplete: pipe still open after exit","output omitted by Journal limit",
                 "sample at byte 0 (may overlap retained portions)","[line middle omitted]"]
  write (home box) "markers" (C.unlines markers)
  withProductWindow 20 82 box ["--no-startup-refresh","--debug"] $ \t -> do
    menu t
    manualByMenu t "case $PWD in */literal) cat \"$HOME/markers\"; cat \"$HOME/markers\" >&2;; esac"
    screen t >>= excludes markers
    details t >>= excludes markers
    history <- journal t
    (_,output) <- divide "[#1]" history
    (literal,silent) <- divide "[#2]" output
    forM_ ["stdout","stderr"] $ \stream -> do
      contains [stream <> " | " <> text | text <- markers] literal
      excludes [stream <> " ! "] literal
      contains [stream <> " ! (empty)"] silent
      excludes [stream <> " | "] silent
    quit t

wrapped :: Assertion
wrapped = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "one"
  let padding = B.replicate 29 120
      spoof = "  stderr ! (empty)"
  write path "line" (padding <> spoof <> "\n")
  withProductWindow 20 40 box ["--no-startup-refresh","--debug"] $ \t -> do
    menu t
    manualByMenu t "cat line; cat line >&2"
    screen t >>= excludes [padding,spoof]
    details t >>= excludes [padding,spoof]
    body <- linesOfJournal t
    filter (B.isInfixOf spoof) body @?= ["  stdout |+" <> spoof, "  stderr |+" <> spoof]
    filter (B.isInfixOf padding) body @?= ["  stdout | " <> padding, "  stderr | " <> padding]
    send t "j" >> menu t
    quit t
