{-# LANGUAGE OverloadedStrings #-}

-- | Read the frame that is still on the terminal once the next input is
-- wanted. A row in the transcript alone may already have scrolled away.
module NavigationTests (navigationTests) where

import Control.Exception (bracket_, finally)
import Control.Monad (forM, forM_, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isDigit, toLower)
import Data.List (isPrefixOf, sort)
import Sandbox
import System.Directory (doesPathExist, listDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.Info (os)
import Tags.Native (fingerprint)
import Terminal
import TerminalTests
import Test.Tasty
import Test.Tasty.HUnit

navigationTests :: TestTree
navigationTests = testGroup "navigation"
  [ testCase "a fresh multibyte filter keeps continuous text and drops post-line keys" textInput
  , testCase "one footer, empty views, direct switches, return and Dirty" emptyViews
  , testCase "type-ahead stops at startup, submenus and executable text" earlyInput
  , testCase "scan numbers survive exclusions, filtering, held work and priority order" numbers
  , testCase "equal, escaped, clipped and reference-like names have distinct paths" names
  , testCase "both views page to their limits and clamp on resize without effects" pages
  , testCase "short overviews fit numbered rows before and after overflow" shortOverviews
  , testCase "short overviews keep a marked row and count with filtered-out failures" shortProblems
  , testCase "both pages fit a compact menu at 24 columns by 8 rows" compactPages
  , testCase "filtered review uses scan numbers and needs separate consent" review
  ]

decimal :: Int -> ByteString
decimal = C.pack . show

contains :: ByteString -> [ByteString] -> Assertion
contains frame wanted = forM_ wanted $ \word ->
  assertBool ("missing " ++ show word ++ " in\n" ++ C.unpack frame) (B.isInfixOf word frame)

-- Read numbers from the screen, independent of the product's path map and
-- the older test helpers that present a row as a name followed by its fields.
table :: ByteString -> [[ByteString]]
table frame = takeWhile numbered $ dropWhile null $ drop 1 $
  dropWhile ((/= ["#", "Name"]) . take 2) (map C.words (C.lines frame))
  where
    numbered (n : _ : _) = C.all isDigit n
    numbered _ = False

pairs :: ByteString -> [[ByteString]]
pairs = map (take 2) . table

footer :: Int -> Int -> Terminal -> IO ByteString
footer height width t = do
  frame <- screen t
  let controls = ["(F)ilter","(A)ction","(U)pdate","(T)ag","(D)etails","(J)ournal","(Q)uit"]
      visible = filter (not . null . C.words) (C.lines frame)
      bar = dropWhile (not . B.isInfixOf "(F)ilter") visible
      labels text = [part | word <- C.words text, let part = C.takeWhile (/= ',') word, elem part controls]
  assertEqual (C.unpack frame) controls (labels frame)
  assertEqual (C.unpack frame) controls (concatMap labels bar)
  assertBool (C.unpack frame) (not (null bar) && all (not . null . labels) bar
    && all ((<= width) . B.length) bar && screenLineCount width frame < height
    && notElem ["(D)etails"] (map C.words visible))
  when (width >= 90) (length bar @?= 1)
  when (width == 50) (length bar @?= 2)
  return frame

nextFrame :: Terminal -> ByteString -> IO ByteString
nextFrame t key = send t key >> menu t >> screen t

page :: ByteString -> Int -> ByteString -> IO Int
page title expected frame = do
  let headers = [x | line <- C.lines frame, Just x <- [B.stripPrefix (title <> " ") line]]
      number x = do
        (current,rest) <- C.readInt x
        (total,_) <- B.stripPrefix "/" rest >>= C.readInt
        return (current,total)
  case [position | Just position <- map number headers] of
    [(current,total)] -> do
      assertEqual (C.unpack frame) expected current
      assertBool (C.unpack frame) (current <= total)
      let lower = C.map toLower frame
      assertBool (C.unpack frame) (any (flip B.isInfixOf lower) ["back","dashboard","(d)ashboard","return","close"])
      when (total > 1) (contains frame ["(N)ext","(P)revious"])
      return total
    _ -> assertFailure (C.unpack frame)

quit :: Terminal -> Assertion
quit t = send t "q" >> waitExit t >>= (@?= ExitSuccess)

emptyViews :: Assertion
emptyViews = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "one"
  forM_ [(26,120),(11,50)] $ \(height,width) ->
    withProductWindow height width box [] $ \t -> do
      menu t
      let visible = footer height width t
          go key = nextFrame t key >> visible
      first <- visible
      pairs first @?= [["1","one"]]
      forgetCalls box
      before <- snapshotWithGitDirectory box path
      forM_ [("d","Details"),("j","Journal"),("d","Details")] $ \(key,title) -> do
        frame <- go key
        total <- page title 1 frame
        let lower = C.map toLower frame
        assertBool (C.unpack frame) (any (flip B.isInfixOf lower) ["no ","nothing","empty","yet"])
        go "p" >>= (@?= frame)
        when (total == 1) (go "n" >>= (@?= frame))
      go "d" >>= (@?= first)
      void (go "j")
      go "j" >>= (@?= first)
      forM_ ["D","J","n","p"] $ \key -> go key >>= (@?= first)
      void (go "d")
      toggleDirty t
      pairs <$> visible >>= (@?= [])
      toggleDirty t
      visible >>= (@?= first)
      recordedCalls box >>= (@?= [])
      snapshotWithGitDirectory box path >>= assertUnchanged "navigation" before
      quit t

earlyInput :: Assertion
earlyInput = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "one"
  let marker = home box </> "line"
      environment = productEnvironment box
  -- The shell consumes one canonical line before exec. The rest of the
  -- same write is already queued for the first menu, even without a job.
  program <- productExecutable
  requireSafeRepositories box environment (scanRoot box)
  onTerminal environment (sandboxRoot box) "/bin/sh"
    ["-c","echo starting; read ready && exec \"$@\"","sh",program,"--path",scanRoot box,"--no-startup-refresh"] $ \t -> do
      waitFor t "starting" >> waitLineRead t
      send t "go\ruq\r" >> menu t
      settled t ["not read"]
      nextFrame t "j" >>= page "Journal" 1 >>= (@?= 1)
      recordedCalls box >>= (@?= [])
      quit t
  holdCommand box "status"
  withProduct box [] (\t -> do
    waitHeld box "status" 1 >>= (@?= [path])
    send t "uq"
    stillHeld box "status"
    releaseCommand box "status"
    menu t
    endedByRelease box "status"
    refreshes box >>= (@?= [path])
    forgetCalls box
    -- 'u' would force a refresh at each of these new menus.
    nextFrame t "du" >>= page "Details" 1 >>= (@?= 1)
    nextFrame t "ju" >>= page "Journal" 1 >>= (@?= 1)
    pairs <$> nextFrame t "ju" >>= (@?= [["1","one"]])
    send t "fd" >> waitFor t "(D)irty" >> waitKeyRead t
    pairs <$> nextFrame t "d" >>= (@?= [])
    clearFilters t
    send t "ta" >> waitFor t "(A)dd" >> waitKeyRead t
    void (nextFrame t "x")
    doesPathExist (home box </> ".config/repoconductor/tags.shi") >>= (@?= False)
    recordedCalls box >>= (@?= [])
    send t "am" >> waitFor t "(M)anual" >> waitKeyRead t
    send t "mecho early >> \"$HOME/line\"\r"
    waitFor t "Command:" >> waitLineRead t
    doesPathExist marker >>= (@?= False)
    send t "echo fresh >> \"$HOME/line\"\r" >> menu t
    B.readFile marker >>= (@?= "fresh\n")
    refreshes box >>= (@?= [path])
    quit t) `finally` releaseCommand box "status"

-- Collect every page after a view switch. The short names checked here fit
-- on their own lines, while diagnostics can span any number of pages.
collect :: Terminal -> ByteString -> ByteString -> IO ByteString
collect t key title = do
  first <- nextFrame t key
  count <- page title 1 first
  rest <- forM [2..count] $ \index -> do
    frame <- nextFrame t "n"
    page title index frame >>= (@?= count)
    return frame
  return (C.unlines (first:rest))

numbers :: Assertion
numbers = withSandbox $ \box -> do
  let entries = ["a","b-use","c","d","e-use","f","g","h","i-use","j","k"]
      allRows = zipWith (\n name -> [decimal n,C.pack name]) [1..] entries
      chosen = [["2","b-use"],["5","e-use"],["9","i-use"]]
      selected = map (scanRoot box </>) ["b-use","e-use","i-use"]
      marker = home box </> "order"
  mapM_ (newRepo box) ("aa-ignored":entries)
  write (home box) ".config/repoconductor/config.toml"
    "discovery.ignored_paths = ['~/../work/aa-ignored']\n"
  withProduct box ["--no-startup-refresh","-j","1"] $ \t -> do
    menu t
    first <- footer 40 100 t
    pairs first @?= allRows
    let headings = [C.words line | line <- C.lines first, take 1 (C.words line) == ["#"]]
    headings @?= [["#","Name","Branch","Status","<-","->","M","Job","Tag"]]
    filterBy t "n" "use"
    pairs <$> screen t >>= (@?= chosen)
    recordedCalls box >>= (@?= [])
    promptBy t [("a","(M)anual"),("m","Command:")]
    bracket_ (holdCommand box "manual") (releaseCommand box "manual") $ do
      send t "hold-manual && pwd >> \"$HOME/order\"; case \"$PWD\" in */e-use) echo cause-five >&2; exit 27;; esac\r"
      waitHeld box "manual" 1 >>= (@?= take 1 selected)
      waitForAll t ["Running ...","run","wait"]
      -- Wait for the complete running frame even if the PTY split a write.
      live <- eventually "all numbered rows in the running frame" $ do
        quietFor t 1
        frame <- screen t
        return (if length (table frame) == 11 && B.isInfixOf "run" frame then Just frame else Nothing)
      pairs live @?= allRows
      [take 2 line | line <- table live, elem "run" line] @?= take 1 chosen
      [take 2 line | line <- table live, elem "wait" line] @?= drop 1 chosen
      send t "uq"
      stillHeld box "manual"
    menu t
    endedByRelease box "manual"
    pairs <$> screen t >>= (@?= chosen)
    lines <$> readFile marker >>= (@?= selected)
    refreshes box >>= (@?= selected)
    forgetCalls box
    clearFilters t
    filterBy t "n" "k"
    pairs <$> screen t >>= (@?= [["11","k"]])
    journal <- collect t "j" "Journal"
    contains journal ["[#2] b-use","[#5] e-use","[#9] i-use","cause-five"]
    details <- collect t "d" "Details"
    contains details ["[#5] e-use","cause-five"]
    pairs <$> nextFrame t "d" >>= (@?= [["11","k"]])
    resizeTerminal t 11 50
    clearFilters t
    short <- footer 11 50 t
    take 1 (pairs short) @?= [["5","e-use"]]
    contains short ["err"]
    lines <$> readFile marker >>= (@?= selected)
    recordedCalls box >>= (@?= [])
    filterBy t "n" "k"
    promptBy t [("a","(M)anual"),("m","Command:")]
    bracket_ (holdCommand box "status") (releaseCommand box "status") $ do
      send t "true\r"
      waitHeld box "status" 1 >>= (@?= [scanRoot box </> "k"])
      live <- eventually "numbered running row in a short refresh" $ do
        quietFor t 2
        frame <- screen t
        let running = [take 2 row | row <- table frame, "run" `elem` row]
        return (if "Refreshing" `B.isInfixOf` frame && running == [["11","k"]] then Just frame else Nothing)
      assertBool (C.unpack live) (screenLineCount 50 live < 11)
      stillHeld box "status"
    menu t
    endedByRelease box "status"
    refreshes box >>= (@?= [scanRoot box </> "k"])
    quit t

names :: Assertion
names = withSandbox $ \box -> do
  let long = replicate 65 'x'
      paths = ["[#9]guest","a/project","b/project","odd\ESCname",long]
      labels = ["[#1] \"[#9]guest\"","[#2] a/project","[#3] b/project","[#4] \"odd\\x1bname\"","[#5] " <> C.pack long]
  mapM_ (newRepo box) paths
  withProductWindow 28 90 box ["--no-startup-refresh"] $ \t -> do
    menu t
    frame <- footer 28 90 t
    [n | n:_ <- table frame] @?= map decimal [1..5]
    take 3 (pairs frame) @?= [["1","\"[#9]guest\""],["2","project"],["3","project"]]
    details <- collect t "d" "Details"
    contains details labels
    recordedCalls box >>= (@?= [])
    -- The Action menu is usable directly from Details.
    manualByMenu t "echo present"
    refreshes box >>= (@?= sort (map (scanRoot box </>) paths))
    forgetCalls box
    journal <- collect t "j" "Journal"
    contains journal labels
    raw <- transcript t
    assertBool "unescaped name in the terminal" (not (B.isInfixOf "odd\ESCname" raw))
    recordedCalls box >>= (@?= [])
    quit t

-- Compact controls still have a real key boundary. Never relax the
-- full-caption assertions used by the normal-sized cases.
smallFrame :: Int -> Int -> Terminal -> IO ByteString
smallFrame height width t = do
  waitFor t "(Q)"
  waitKeyRead t
  frame <- screen t
  compactBar height width frame
  return frame

compactBar :: Int -> Int -> ByteString -> Assertion
compactBar height width frame = do
  let bar = dropWhile (not . B.isPrefixOf "(F)") (C.lines frame)
  assertEqual (C.unpack frame) ["(F)","(A)","(U)","(T)","(D)","(J)","(Q)"] (concatMap C.words bar)
  assertBool (C.unpack frame) (screenLineCount width frame < height)

shortOverviews :: Assertion
shortOverviews = withSandbox $ \box -> do
  forM_ [1..5::Int] $ \count -> do
    path <- repoPath <$> newRepo box ("r" ++ show count)
    forgetCalls box
    before <- snapshotWithGitDirectory box path
    let expected = [[decimal i,"r" <> decimal i] | i <- [1..count]]
        check height width t = do
          -- The larger neighbours can keep the full menu with a short
          -- count for five rows. Up to four fit in full with short labels.
          let captions = count == 1 || (count == 5 && width > 24)
          frame <- if captions then menu t >> footer height width t else smallFrame height width t
          contains frame ["# Name","Job"]
          let shown = pairs frame
              fitsAll = count <= height - 3 - (if width >= 27 then 1 else 2)
          if fitsAll then do
            assertEqual (C.unpack frame) expected shown
            assertBool (C.unpack frame) (not ("Showing " `B.isInfixOf` frame))
          else do
            assertBool (C.unpack frame) (not (null shown) && length shown < count)
            shown @?= take (length shown) expected
            contains frame ["Showing " <> decimal (length shown) <> " of " <> decimal count <> " selected"]
            when (height == 8 && width == 24) (contains frame ["selected repositories"])
          return frame
    withProductWindow 8 24 box ["--no-startup-refresh"] $ \t -> do
      original <- check 8 24 t
      send t "du"
      detail <- smallFrame 8 24 t
      contains detail ["Details 1/","n/p  d back"]
      send t "j"
      smallFrame 8 24 t >>= \frame -> contains frame ["Journal 1/","No Manual commands yet."]
      send t "j"
      check 8 24 t >>= (@?= original)
      when (count >= 3) $ forM_ [(7,24),(9,25),(8,27)] $ \(height,width) -> do
        send t "d" >> waitFor t "(Q)" >> waitKeyRead t
        resizeTerminal t height width
        send t "d"
        void (check height width t)
      resizeTerminal t 4 24
      send t "j" >> waitFor t "(Q)" >> waitKeyRead t
      send t "j"
      smallFrame 4 24 t >>= \frame -> contains frame ["Resize"]
      resizeTerminal t 35 120
      void (nextFrame t "j")
      void (nextFrame t "j")
      pairs <$> footer 35 120 t >>= (@?= expected)
      quit t
    recordedCalls box >>= (@?= [])
    snapshotWithGitDirectory box path >>= assertUnchanged "short overview" before

shortProblems :: Assertion
shortProblems = withSandbox $ \box -> do
  forM_ [1..11::Int] $ \i -> void (newRepo box ("a" ++ show i))
  path <- repoPath <$> newRepo box "last"
  forgetCalls box
  withProductWindow 40 120 box ["--no-startup-refresh"] $ \t -> do
    menu t
    filterBy t "n" "last"
    manualByMenu t "echo X >&2; exit 29"
    settled t ["last | Manual | err","Exited with status 29"]
    refreshes box >>= (@?= [path])
    clearFilters t
    forgetCalls box
    before <- snapshotWithGitDirectory box path
    let shrink readFrame = do
          void (nextFrame t "j")
          resizeTerminal t 8 24
          send t "j"
          readFrame
        inspect = do
          resizeTerminal t 40 120
          readDetails t ["[#12] last","Manual","stderr | X","Exited with status 29"]
          void (nextFrame t "d")
    marked <- shrink (smallFrame 8 24 t)
    assertEqual (C.unpack marked) [["12","last"]] (pairs marked)
    assertBool (C.unpack marked) (any (elem "err") (table marked))
    contains marked ["Showing 1 of 12 selected","[#12]","Manual","err","X"]
    inspect
    filterBy t "n" "!a2"
    filtered <- shrink (smallFrame 8 24 t)
    pairs filtered @?= [["12","last"]]
    contains filtered ["Showing 1 of 11 selected","[#12]","Manual","err","X"]
    inspect
    clearFilters t
    filterBy t "n" "absent"
    hidden <- shrink (menu t >> footer 8 24 t)
    pairs hidden @?= []
    contains hidden ["[#12]","Manual","err","X"]
    inspect
    clearFilters t
    pairs <$> screen t >>= assertBool "lost original scope" . (== 12) . length
    recordedCalls box >>= (@?= [])
    snapshotWithGitDirectory box path >>= assertUnchanged "short failure" before
    quit t

compactPages :: Assertion
compactPages = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "project"
  forgetCalls box
  before <- snapshotWithGitDirectory box path
  withProductWindow 8 24 box ["--no-startup-refresh"] $ \t -> do
    menu t
    original <- footer 8 24 t
    let press key = send t key >> waitFor t "(Q)" >> waitKeyRead t >> screen t
        check title key index frame = do
          compactBar 8 24 frame
          contains frame [title <> " " <> decimal index <> "/", "n/p  " <> key <> " back"]
          let body = takeWhile (not . B.isPrefixOf "n/p") (drop 1 (C.lines frame))
          assertBool (C.unpack frame) (not (null (C.words (B.concat body))))
    details <- press "d"
    check "Details" "d" 1 details
    press "pu" >>= (@?= details)
    press "nu" >>= check "Details" "d" 2
    press "p" >>= (@?= details)
    journal <- press "j"
    check "Journal" "j" 1 journal
    contains journal ["No Manual commands yet."]
    press "nu" >>= check "Journal" "j" 2
    press "p" >>= (@?= journal)
    press "n" >>= check "Journal" "j" 2
    resizeTerminal t 35 120
    wide <- nextFrame t "n"
    page "Journal" 1 wide >>= (@?= 1)
    void (footer 35 120 t)
    resizeTerminal t 4 24
    tiny <- press "d"
    compactBar 4 24 tiny
    contains tiny ["Resize"]
    resizeTerminal t 8 24
    press "p" >>= (@?= details)
    nextFrame t "d" >>= (@?= original)
    quit t
  recordedCalls box >>= (@?= [])
  snapshotWithGitDirectory box path >>= assertUnchanged "compact views" before

pages :: Assertion
pages = withSandbox $ \box -> do
  path <- repoPath <$> newRepo box "one"
  withProductWindow 15 58 box ["--no-startup-refresh"] $ \t -> do
    menu t
    manualByMenu t "i=1; while [ $i -le 30 ]; do echo part-$i-end >&2; i=$((i+1)); done; exit 29"
    refreshes box >>= (@?= [path])
    -- An unintended rescan can change the table even without a Git query.
    late <- newRepo box "late"
    requireSafeRepositories box (productEnvironment box) (repoPath late)
    forgetCalls box
    before <- snapshotWithGitDirectory box path
    let visible = footer 15 58 t
        go key = nextFrame t key >> visible
        markers = ["part-" <> decimal i <> "-end" | i <- [1..30]]
        walk key title = do
          first <- go key
          total <- page title 1 first
          assertBool (C.unpack first) (total > 1)
          go "p" >>= (@?= first)
          rest <- forM [2..total] $ \index -> do
            frame <- go "nu"
            page title index frame >>= (@?= total)
            return frame
          contains (C.unlines (first:rest)) markers
          go "n" >>= (@?= last (first:rest))
          go "p" >>= page title (total-1) >>= (@?= total)
          go "n" >>= (@?= last (first:rest))
          return first
    dashboard <- visible
    details <- walk "dd" "Details"
    journal <- walk "jj" "Journal"
    resizeTerminal t 90 140
    void (nextFrame t "n")
    wide <- footer 90 140 t
    page "Journal" 1 wide >>= (@?= 1)
    contains wide markers
    resizeTerminal t 15 58
    go "p" >>= (@?= journal)
    go "d" >>= (@?= details)
    go "du" >>= (@?= dashboard)
    recordedCalls box >>= (@?= [])
    snapshotWithGitDirectory box path >>= assertUnchanged "page changes and resize" before
    quit t

review :: Assertion
review = withSandbox $ \box -> do
  [a,b,_,_,e] <- mapM (fmap repoPath . newRepo box) ["a","b-use","c","d","e-use"]
  let old = "a/hidden\nb-use/blue\ne-use/red\n"
      store = home box </> ".config/repoconductor/tags.shi"
      directory = takeDirectory store
      unchanged = do
        B.readFile store >>= (@?= old)
        listDirectory directory >>= (@?= ["tags.shi"])
  write (home box) ".config/repoconductor/tags.shi" old
  stamp <- fingerprint b
  let bound = C.pack (unlines ["RepoConductor tags 1","Pending Slash \"a\" [\"hidden\"]",
                  "Pending Slash \"e-use\" [\"red\"]","Bound " ++ show b ++ " (" ++ show stamp ++ ") [\"blue\"]","End 3"])
  withProduct box ["--no-startup-refresh"] $ \t -> do
    menu t
    filterBy t "n" "use"
    let selection = pairs <$> screen t >>= (@?= [["2","b-use"],["5","e-use"]])
        choose = do
          send t "t" >> waitForAll t ["Selected: 2 of 5","(V)iew"] >> waitKeyRead t
          send t "v" >> waitFor t "Repository number" >> waitLineRead t
          shown <- screen t
          let choices = [C.words line | line <- C.lines shown, any (flip B.isInfixOf line . C.pack . show) [a,b,e]]
          choices @?= ["2" : C.words (C.pack (show b)), "5" : C.words (C.pack (show e))]
        preview answer = do
          choose
          send t answer
          waitFor t "y = bind"
          when (os == "linux") (waitAnswered t)
          waitKeyRead t
          frame <- screen t
          contains frame [C.pack (show b),"blue"]
          assertBool (C.unpack frame) (not (B.isInfixOf (C.pack (show e)) frame))
          unchanged
    selection
    choose
    send t "1\r" >> menu t
    transcript t >>= assertBool "hidden number offered a binding" . not . B.isInfixOf "y = bind"
    selection
    unchanged
    preview "2\ry"
    send t "n" >> menu t
    settled t ["Tag review cancelled"]
    unchanged
    void (nextFrame t "j")
    void (nextFrame t "j")
    settled t ["Tag review cancelled"]
    preview "2\r"
    send t "y" >> menu t
    selection
    B.readFile store >>= (@?= bound)
    backups <- filter (isPrefixOf "tags.shi.backup-") <$> listDirectory directory
    case backups of
      [backup] -> B.readFile (directory </> backup) >>= (@?= old)
      _ -> assertFailure (show backups)
    recordedCalls box >>= (@?= [])
    quit t

textInput :: Assertion
textInput = withSandbox $ \box -> do
  _ <- newRepo box "one"
  _ <- newRepo box "two"
  withProductOn box [("LC_ALL","en_US.UTF-8")] (scanRoot box) ["--no-startup-refresh"] $ \t -> do
    menu t
    send t "f" >> waitFor t "(N)ame" >> waitKeyRead t
    send t "n" >> waitFor t "Name: " >> waitKeyRead t
    send t "\xc3\xa9xyz"
    waitFor t "Name: \xc3\xa9xyz" >> waitKeyRead t
    send t "\DEL\DEL\DEL\DELtwo\ruq" >> menu t
    pairs <$> screen t >>= (@?= [["2","two"]])
    recordedCalls box >>= (@?= [])
    promptBy t [("a","(M)anual"),("m","Command:")]
    send t "echo first > $HOME/ran\ruq"
    menu t
    void (nextFrame t "j")
    refreshes box >>= (@?= [scanRoot box </> "two"])
    readFile (home box </> "ran") >>= (@?= "first\n")
    quit t
