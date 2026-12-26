-- | The conversation before anything is changed: read the repositories, show what would happen, ask.
module Publish.Confirm (Confirmed(..), confirm, terminalCharset) where

import Control.Exception (throwIO)
import Control.Monad (forM_)
import Control.Monad.Except (ExceptT(..), catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import GitJobs (Targets, authorize, current, unmoved)
import GitOverlap (Overlap, receivers)
import Measure (Scope(OwnWorktree))
import Data.ByteString (ByteString)
import System.IO (hFlush, hGetEncoding, stdout)
import Concurrency (runBounded)
import OS (getKeyAtQuestion, whileBusy)
import Publish.Decide
import Publish.Git
import Publish.Model
import Publish.Screen
import Publish.Text (Charset(..), pathBytes)
import Static (clearScreen)

-- | What the user said yes to: these decisions, for these repositories, under this policy.
data Confirmed = Confirmed Inclusion [(FilePath, Decision)] (Map.Map FilePath Overlap)

-- | Asks until the user confirms or cancels. Every preview is made from a fresh look at the same repositories, and
-- every question waits for a key that was pressed after it had appeared. Without a confirmation there are lines that
-- say so.
confirm :: Targets -> Git -> Int -> Charset -> [(FilePath, String)] -> ByteString -> IO (Either [String] Confirmed)
confirm targets how limit charset repositories message = ask TrackedOnly
  where
    asking' action = whileBusy action >>= \(result, trouble) -> maybe (return result) (throwIO . userError) trouble
    ask inclusion = do
      putStrLn "\nReading the repositories ..."
      hFlush stdout
      let inspect directory = runExceptT (examine directory `catchError` elsewhere directory)
          -- The refusal stands. Only a look at the same directory can say which repository Git found instead.
          elsewhere directory why = do
            facts <- liftIO (observe (guardedBy (runExceptT (unmoved targets directory)) how) directory)
            case decide inclusion facts of
              decision@(Refused [NotItsOwnRepository _]) -> return (decision, Nothing)
              _ -> throwError why
          examine directory = do
            acting <- authorize targets how OwnWorktree directory
            decision <- liftIO (decide inclusion <$> observe acting directory)
            routes <- case decision of
              Publish plan -> Just <$> ExceptT (receivers directory (planPushAddresses plan))
              _ -> return Nothing
            current targets directory
            return (decision,routes)
      -- Nothing has been changed yet, so an unusable terminal can end this at once.
      observed <- asking' $ runBounded limit [(directory, inspect directory) | (directory, _) <- repositories]
                    (\_ -> return ()) (\_ _ -> return ())
      let decisions = [(directory, either (unreadable . pathBytes) (either unreadable fst) result)
                      | (directory, result) <- observed]
          claims = Map.fromList [(directory, routes) | (directory, Right (Right (_,Just routes))) <- observed]
          unreadable trouble = Refused [Unreadable trouble]
          count = length [() | (_, Publish _) <- decisions]
          named = zipWith (\(_, name) (_, decision) -> (name, decision)) repositories decisions
      putStr clearScreen
      forM_ (previewLines charset inclusion message named) putStrLn
      answer <- getKeyAtQuestion (putStr (questionLine inclusion count))
      putStrLn ""
      case answerFor (count > 0) <$> answer of
        Right Confirm         -> return (Right (Confirmed inclusion decisions claims))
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
