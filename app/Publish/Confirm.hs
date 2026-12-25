-- | The conversation before anything is changed: read the repositories, show what would happen, ask.
module Publish.Confirm (Confirmed(..), confirm, terminalCharset) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import System.IO (hFlush, hGetEncoding, stdout)
import Concurrency (runBounded)
import OS (getKeyAtQuestion)
import Publish.Decide
import Publish.Git
import Publish.Model
import Publish.Screen
import Publish.Text (Charset(..), pathBytes)
import Static (clearScreen)

-- | What the user said yes to: these decisions, for these repositories, under this policy.
data Confirmed = Confirmed Inclusion [(FilePath, Decision)]

-- | Asks until the user confirms or cancels. Every preview is made from a fresh look at the same repositories, and
-- every question waits for a key that was pressed after it had appeared. Without a confirmation there are lines that
-- say so.
confirm :: (FilePath -> IO (Either String ())) -> Git -> Int -> Charset -> [(FilePath, String)] -> ByteString -> IO (Either [String] Confirmed)
confirm permit how limit charset repositories message = ask TrackedOnly
  where
    ask inclusion = do
      putStrLn "\nReading the repositories ..."
      hFlush stdout
      let inspect directory = permit directory >>= either fail (const (observe how directory))
      observed <- runBounded limit [(directory, inspect directory) | (directory, _) <- repositories]
                    (\_ -> return ()) (\_ _ -> return ())
      let decisions = [(directory, either unreadable (decide inclusion) facts) | (directory, facts) <- observed]
          unreadable trouble = Refused [Unreadable (pathBytes trouble)]
          count = length [() | (_, Publish _) <- decisions]
          named = zipWith (\(_, name) (_, decision) -> (name, decision)) repositories decisions
      putStr clearScreen
      forM_ (previewLines charset inclusion message named) putStrLn
      answer <- getKeyAtQuestion (putStr (questionLine inclusion count))
      putStrLn ""
      case answerFor (count > 0) <$> answer of
        Right Confirm         -> return (Right (Confirmed inclusion decisions))
        Right SwitchUntracked -> ask (if inclusion == TrackedOnly then WithUntracked else TrackedOnly)
        Right Cancel          -> return (Left ["Commit & Push cancelled. Nothing was changed."])
        Left reason           -> return (Left
          [ "Commit & Push refused: " ++ reason ++ ". Nothing was changed."
          , "On Linux the terminal has to report that it received the question before a key can answer it." ])

-- | What can be printed without an error.
terminalCharset :: IO Charset
terminalCharset = do
  encoding <- hGetEncoding stdout
  return $! if fmap show encoding == Just "UTF-8" then Utf8 else AsciiOnly
