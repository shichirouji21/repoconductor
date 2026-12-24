{-# LANGUAGE OverloadedStrings #-}

-- | Git's machine-readable output, turned into values. Anything unexpected is an error, never a guess.
module Publish.Parse
  ( Status(..), StatusEntry(..), parseStatus
  , TreeChange(..), LineCount(..), parseChanges, parseRawChanges
  , parseStagedPaths
  , parseConfig, parseConfigRecords, validObjectId
  , kindBetween, isSubmoduleMode, isLinkMode
  , quotedPath
  ) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isHexDigit)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Publish.Model

-- | @git status --porcelain=v2 -z --branch --no-renames --untracked-files=all@
data Status = Status
  { statusCommit    :: ByteString              -- ^ HEAD's commit, or @(initial)@
  , statusDistance  :: Maybe Distance
  , statusEntries   :: Map Path StatusEntry
  , statusUnmerged  :: [Path]
  , statusUntracked :: [Path]                  -- ^ a nested repository ends with @/@
  } deriving (Eq, Show)

data StatusEntry = StatusEntry
  { inIndex     :: Char                        -- ^ how the index differs from HEAD, @.@ when it does not
  , inWorktree  :: Char                        -- ^ how the working tree differs from the index
  , isSubmodule :: Bool
  , indexMode   :: ByteString
  } deriving (Eq, Show)

parseStatus :: ByteString -> Either Trouble Status
parseStatus output = finish <$> foldl step (Right (Status "" Nothing Map.empty [] [])) (nulTerminated output)
  where
    finish status = status
      { statusUnmerged = reverse (statusUnmerged status), statusUntracked = reverse (statusUntracked status) }

    step (Left trouble) _ = Left trouble
    step (Right status) record = case C.uncons record of
      Just ('#', rest) -> header status (C.words rest)
      Just ('1', _)    -> entry status record
      Just ('u', _)    -> case C.split ' ' record of
        fields | length fields >= 11 ->
          Right status { statusUnmerged = afterFields 10 record : statusUnmerged status }
        _ -> unexpected
      Just ('?', _)    -> Right status { statusUntracked = B.drop 2 record : statusUntracked status }
      _                -> unexpected

    header status ["branch.oid", commit] = Right status { statusCommit = commit }
    header status ["branch.ab", ahead, behind] =
      case (signed '+' ahead, signed '-' behind) of
        (Just a, Just b) -> Right status { statusDistance = Just (Distance a b) }
        _                -> Left "git status: unexpected ahead and behind counts"
    header status _ = Right status

    entry status record = case C.split ' ' record of
      (_ : xy : sub : _ : modeIndex : _ : _ : _ : _ : _)
        | [x, y] <- C.unpack xy ->
            let value = StatusEntry { inIndex = x, inWorktree = y, isSubmodule = "S" `B.isPrefixOf` sub, indexMode = modeIndex }
            in Right status { statusEntries = Map.insert (afterFields 8 record) value (statusEntries status) }
      _ -> unexpected

    signed sign text = case C.uncons text of
      Just (char, digits) | char == sign, Just (number, "") <- C.readInt digits -> Just number
      _ -> Nothing

    unexpected = Left "git status: unexpected record"

-- | One path that differs between two trees, or between a tree and the working tree.
data TreeChange = TreeChange
  { oldMode   :: ByteString
  , newMode   :: ByteString
  , oldObject :: ByteString
  , treePath  :: Path
  } deriving (Eq, Show)

-- | What @--numstat@ says about a path's content.
data LineCount = Lines | BinaryContent
  deriving (Eq, Show)

-- | @git diff --raw --numstat -z --no-renames@: first the raw records, then the line counts.
parseChanges :: ByteString -> Either Trouble ([TreeChange], Map Path LineCount)
parseChanges output = do
  records <- terminatedChanges "git diff: incomplete records" output
  (raw, rest) <- rawRecords records
  counts <- mapM count rest
  return (raw, Map.fromList counts)
  where
    count record = case C.split '\t' record of
      ("-" : "-" : _ : _) | not (B.null path) -> Right (path, BinaryContent)
      (added : removed : _ : _)
        | decimal added, decimal removed, not (B.null path) -> Right (path, Lines)
      _ -> Left "git diff: unexpected record"
      where path = afterTabs record
    afterTabs = B.drop 1 . C.dropWhile (/= '\t') . B.drop 1 . C.dropWhile (/= '\t')

-- | @git diff-tree -r --raw -z --no-renames@
parseRawChanges :: ByteString -> Either Trouble [TreeChange]
parseRawChanges output = do
  records <- terminatedChanges "git diff-tree: incomplete records" output
  (raw, rest) <- rawRecords records
  case rest of
    []         -> Right raw
    _ : _      -> Left "git diff-tree: unexpected record"

rawRecords :: [ByteString] -> Either Trouble ([TreeChange], [ByteString])
rawRecords (record : path : rest)
  | Just (':', fields) <- C.uncons record = case C.words fields of
      [old, new, oldId, newId, status]
        | validMode old, validMode new, validObjectId oldId, validObjectId newId
        , B.length oldId == B.length newId, validChangeStatus old new status, not (B.null path) -> do
            (more, others) <- rawRecords rest
            return (TreeChange old new oldId path : more, others)
      _ -> Left "git diff: unexpected record"
rawRecords records = Right ([], records)

terminatedChanges :: Trouble -> ByteString -> Either Trouble [ByteString]
terminatedChanges problem output
  | B.null output || B.last output == 0 = Right (nulTerminated output)
  | otherwise = Left problem

validMode :: ByteString -> Bool
validMode mode = mode `elem` ["000000", "040000", "100644", "100755", "120000", "160000"]

validObjectId :: ByteString -> Bool
validObjectId object = B.length object `elem` [40, 64] && C.all isHexDigit object

decimal :: ByteString -> Bool
decimal bytes = not (B.null bytes) && C.all (\char -> char >= '0' && char <= '9') bytes

validChangeStatus :: ByteString -> ByteString -> ByteString -> Bool
validChangeStatus old new status = case C.uncons status of
  Just ('A', "") -> old == "000000" && new /= "000000"
  Just ('D', "") -> old /= "000000" && new == "000000"
  Just ('M', score) -> hasBoth && (B.null score || validScore score)
  Just ('T', "") -> hasBoth
  Just ('U', "") -> True
  _ -> False
  where
    hasBoth = old /= "000000" && new /= "000000"
    validScore score = B.length score <= 3 && decimal score && case C.readInt score of
      Just (number, "") -> number <= 100
      _ -> False

-- | With --stage and -z, each record has mode, object, stage and a tab
-- before the exact pathname. The pathname itself may contain tabs or LF.
parseStagedPaths :: ByteString -> Either Trouble [Path]
parseStagedPaths output
  | B.null output = Right []
  | B.last output /= 0 = invalid
  | otherwise = mapM parseRecord (nulTerminated output)
  where
    invalid = Left "Git ls-files returned incomplete or invalid index data"
    parseRecord record = case C.break (== '\t') record of
      (header, tabAndName)
        | B.length tabAndName > 1
        , [mode, object, stage] <- C.split ' ' header
        , validMode mode, mode /= "000000", validObjectId object
        , stage `elem` ["0", "1", "2", "3"] -> Right (B.drop 1 tabAndName)
      _ -> invalid

-- | @git config -z --get-regexp@: each key with its value, in the order Git reads them.
parseConfig :: ByteString -> [(ByteString, Maybe ByteString)]
parseConfig output = map split (nulTerminated output)
  where
    split record = case C.break (== '\n') record of
      (key, value) | B.null value -> (key, Nothing)
                   | otherwise    -> (key, Just (B.drop 1 value))

parseConfigRecords :: ByteString -> Either Trouble [(ByteString, Maybe ByteString)]
parseConfigRecords output
  | B.null output || B.last output == 0 = Right (parseConfig output)
  | otherwise = Left "Git config returned incomplete records"

-- | The kind of change between two modes; none when the path is on neither side.
kindBetween :: ByteString -> ByteString -> Maybe ChangeKind
kindBetween old new
  | absent old && absent new               = Nothing
  | absent old                             = Just Added
  | absent new                             = Just Deleted
  | B.take 2 old /= B.take 2 new           = Just TypeChanged
  | otherwise                              = Just Modified
  where absent = C.all (== '0')

isSubmoduleMode, isLinkMode :: ByteString -> Bool
isSubmoduleMode = (== "160000")
isLinkMode      = (== "120000")

-- | A path as one line of input for a Git command that reads paths line by line and undoes C-style quoting.
quotedPath :: Path -> ByteString
quotedPath path = "\"" <> B.concatMap quote path <> "\""
  where
    quote byte
      | byte < 0x20 || byte >= 0x7f || byte == 0x22 || byte == 0x5c =
          B.cons 0x5c (B.pack [octal (byte `shiftR` 6), octal (byte `shiftR` 3), octal byte])
      | otherwise = B.singleton byte
    octal value = 0x30 + (value .&. 7)

nulTerminated :: ByteString -> [ByteString]
nulTerminated output = case B.split 0 output of
  []      -> []
  records -> if B.null (last records) then init records else records

-- | What follows the given number of single-space separated fields. A path may contain spaces itself.
afterFields :: Int -> ByteString -> ByteString
afterFields 0 text = text
afterFields n text = afterFields (n - 1) (B.drop 1 (C.dropWhile (/= ' ') text))
