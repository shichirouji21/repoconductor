{-# LANGUAGE OverloadedStrings #-}

module TerminalTests (terminalTests, freshKeyHost) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import System.Directory (canonicalizePath, doesFileExist)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (hFlush, stdout)
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)
import OS (getFreshKey, getSingleChar)
import Sandbox
import Terminal
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.Providers (IsTest(..), singleTest, testPassed)

terminalTests :: TestTree
terminalTests = testGroup "terminal"
  [ singleTest "the executable under test" Identity
  , testGroup "driver"
      [ testCase "reads while it waits, so that a program can write more than the terminal holds" $ withSandbox $ \sandbox ->
          onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) "/bin/sh"
            ["-c", "i=0; while [ $i -lt 20000 ]; do echo line$i; i=$((i+1)); done; echo finished"] $ \terminal -> do
              waitFor terminal "finished"
              text <- plain <$> transcript terminal
              length (filter ("line" `B.isPrefixOf`) (C.lines text)) @?= 20000
      ]
  , testGroup "fresh key"
      [ testCase "keys typed while the program works do not answer" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          send terminal "yun\r"
          release sandbox
          staysOpen terminal 1
      , testCase "keys the program has already read into its buffer do not answer" $ withHost $ \sandbox terminal -> do
          waitFor terminal "two keys>"
          send terminal "acmessage\ryyuy"
          waitFor terminal "line \"message\""
          release sandbox
          staysOpen terminal 1
      , testCase "keys sent together with an answer do not answer the next question" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          release sandbox
          waitFor terminal "question 1>"
          waitKeyRead terminal
          send terminal "uyyu"
          staysOpen terminal 2
      , testCase "a key typed before the question is on the screen does not answer it" $ withHost $ \sandbox terminal -> do
          -- The question is written, but this end does not read it: a terminal that is slow to show it.
          toTheHold terminal
          release sandbox
          _ <- eventually "the question being written" $ do
            there <- doesFileExist (sandboxRoot sandbox </> "written")
            return (if there then Just () else Nothing)
          send terminal "y"
          staysOpen terminal 1
      , testCase "a key sent at the sign of readiness counts, every time" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          release sandbox
          forM_ [1 .. 60 :: Int] $ \n -> do
            waitFor terminal ("question " <> C.pack (show n) <> ">")
            waitKeyRead terminal
            send terminal "u"
            waitFor terminal ("answer " <> C.pack (show n) <> " Just 'u'")
      , testCase "the end of input is no key" $ withHost $ \sandbox terminal -> do
          toTheHold terminal
          release sandbox
          waitFor terminal "question 1>"
          waitKeyRead terminal
          send terminal "\EOT"
          waitFor terminal "answer 1 Just '\\EOT'"
      ]
  , testGroup "isolation through the product"
      [ testCase "its Git calls reach the record and its tag store the sandbox's home" $ withSandbox $ \sandbox -> do
          repo <- newRepo sandbox "single"
          write (repoPath repo) "a" "two\n"
          withProduct sandbox [] $ \terminal -> do
            waitForAll terminal ["single", "main", "(Q)uit"]
            waitKeyRead terminal
            send terminal "q"
            code <- waitExit terminal
            code @?= ExitSuccess
          calls <- recordedCalls sandbox
          assertBool ("no status call in " ++ show calls) (any (("status" `elem`) . callArguments) calls)
          stored <- doesFileExist (home sandbox </> ".config" </> "repoconductor" </> "tags.shi")
          assertBool "no tag store in the sandbox's home" stored
      ]
  ]

-- | The product under test: the executable built next to this suite, or the one the environment names.
productExecutable :: IO FilePath
productExecutable = do
  named <- lookupEnv "REPOCONDUCTOR_EXE"
  path <- case named of
    Just path -> do
      unless (isAbsolute path) $ assertFailure "REPOCONDUCTOR_EXE must be an absolute path"
      return path
    Nothing -> do
      self <- canonicalizePath =<< getExecutablePath
      -- .../t/suite/build/suite/suite and .../x/repoconductor/build/repoconductor/repoconductor
      let build = iterate takeDirectory self !! 5
      return (build </> "x" </> "repoconductor" </> "build" </> "repoconductor" </> "repoconductor")
  exists <- doesFileExist path
  unless exists $ assertFailure ("no executable at " ++ path ++ "; name one in REPOCONDUCTOR_EXE")
  return path

data Identity = Identity

-- | Not a check but a statement for the log: which executable the terminal tests drive.
instance IsTest Identity where
  testOptions = return []
  run _ _ _ = withSandbox $ \sandbox -> do
    path <- productExecutable
    let quiet = (proc path ["--version"]) { env = Just (productEnvironment sandbox), cwd = Just (sandboxRoot sandbox) }
    (_, version, _) <- readCreateProcessWithExitCode quiet ""
    (_, hash, _) <- readCreateProcessWithExitCode
      (proc (realGit sandbox) ["hash-object", "--no-filters", path])
        { env = Just (productEnvironment sandbox), cwd = Just (sandboxRoot sandbox) } ""
    return (testPassed (path ++ "\n" ++ concat (lines version) ++ ", content " ++ concat (lines hash)))

-- | Starts the product on the sandbox's repositories, after checking that they are all inside.
withProduct :: Sandbox -> [String] -> (Terminal -> IO a) -> IO a
withProduct sandbox arguments action = do
  executable <- productExecutable
  let environment = productEnvironment sandbox
  requireSafeRepositories sandbox environment (scanRoot sandbox)
  onTerminal environment (sandboxRoot sandbox) executable (["--path", scanRoot sandbox] ++ arguments) action

-- ---------------------------------------------------------------------------
-- A small program around the product's fresh-key read

-- | Reads two keys and a line as the dashboard does, works until the file @go@ exists, then asks question after
-- question until one is answered with something other than @u@.
freshKeyHost :: FilePath -> IO ()
freshKeyHost directory = do
  putStrLn "two keys>"
  keys <- (\a b -> [a, b]) <$> getSingleChar <*> getSingleChar
  putStrLn ("keys " ++ show keys)
  putStrLn "a line>"
  text <- getLine
  putStrLn ("line " ++ show text)
  work
  ask (1 :: Int)
  where
    work = do
      go <- doesFileExist (directory </> "go")
      unless go (threadDelay 2000 >> work)
    ask n = do
      putStr ("question " ++ show n ++ "> ")
      hFlush stdout
      writeFile (directory </> "written") ""
      key <- getFreshKey
      putStrLn ("answer " ++ show n ++ " " ++ show key)
      when (key == Just 'u') (ask (n + 1))

withHost :: (Sandbox -> Terminal -> IO a) -> IO a
withHost action = withSandbox $ \sandbox -> do
  self <- getExecutablePath
  onTerminal (productEnvironment sandbox) (sandboxRoot sandbox) self ["--fresh-key-host", sandboxRoot sandbox] (action sandbox)

toTheHold :: Terminal -> IO ()
toTheHold terminal = do
  waitFor terminal "two keys>"
  waitKeyRead terminal
  send terminal "a"
  -- The second read follows without a prompt of its own; nothing is discarded here, so the key may come early.
  send terminal "c"
  waitFor terminal "a line>"
  waitLineRead terminal
  send terminal "message\r"
  waitFor terminal "line \"message\""

release :: Sandbox -> IO ()
release sandbox = writeFile (sandboxRoot sandbox </> "go") ""

-- | The question appears and nothing answers it; then a fresh key does.
staysOpen :: Terminal -> Int -> IO ()
staysOpen terminal n = do
  waitFor terminal ("question " <> number <> ">")
  quietFor terminal 300
  text <- plain <$> transcript terminal
  assertBool ("earlier keys answered the question:\n" ++ C.unpack text) (not (("answer " <> number) `B.isInfixOf` text))
  waitKeyRead terminal
  send terminal "y"
  waitFor terminal ("answer " <> number <> " Just 'y'")
  where number = C.pack (show n)
