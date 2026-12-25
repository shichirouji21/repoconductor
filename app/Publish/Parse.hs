{-# LANGUAGE OverloadedStrings #-}

-- | Git's machine-readable output, turned into values. Anything unexpected is an error, never a guess.
module Publish.Parse
  ( Status(..), StatusEntry(..), parseStatus, Summary(..), parseStatusSummary
  , TreeChange(..), LineCount(..), parseChanges, parseRawChanges
  , parseStagedPaths, parseTagList, parseVariableNames
  , parseConfig, parseConfigRecords, validObjectId, validFullRef, parseExactTag
  , kindBetween, isSubmoduleMode, isLinkMode
  , quotedPath
  ) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isHexDigit)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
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
parseStatus output = do
  (BranchHeaders _ oid _ distance, files) <- parsePorcelain StatusPaths output
  let status = List.foldl' addFile (Status oid distance Map.empty [] []) files
  return status { statusUnmerged = reverse (statusUnmerged status), statusUntracked = reverse (statusUntracked status) }
  where
    addFile status file = case file of
      TrackedFile path entry -> status { statusEntries = Map.insert path entry (statusEntries status) }
      UnmergedFile path -> status { statusUnmerged = path : statusUnmerged status }
      UntrackedFile path -> status { statusUntracked = path : statusUntracked status }
      RenamedFile -> status
      IgnoredFile -> status

-- | What the dashboard takes from the status. A header that Git left out stays missing: there are several reasons for
-- that, and none of them is a distance of zero.
data Summary = Summary
  { summaryBranch   :: ByteString            -- ^ in parentheses it need not be a name; the caller asks what HEAD is
  , summaryCommit   :: ByteString            -- ^ HEAD's commit, or @(initial)@
  , summaryUpstream :: Maybe ByteString
  , summaryDistance :: Maybe Distance
  , summaryChanged  :: Int                   -- ^ every entry but the ignored ones
  , summaryUnmerged :: Int
  } deriving (Eq, Show)

-- | The dashboard reads LF-delimited porcelain. Its quoted names only count
-- as records. Publication uses the distinct NUL-delimited reply for path bytes.
parseStatusSummary :: ByteString -> Either Trouble Summary
parseStatusSummary output = do
  (BranchHeaders branch oid upstream distance, files) <- parsePorcelain StatusLines output
  let summary = Summary branch oid upstream distance
        (length [() | file <- files, not (ignored file)]) (length [() | UnmergedFile _ <- files])
      ignored IgnoredFile = True
      ignored _ = False
      late = any (B.isPrefixOf "# ") (dropWhile (B.isPrefixOf "# ") (C.lines output))
  if late then Left "git status: a header after the entries"
    else if not (all validFullRef (("refs/heads/" <> branch) : maybe [] (\name -> ["refs/" <> name]) upstream))
      then Left "Git returned incomplete or invalid branch status"
    else if C.all (== '0') oid then Left "git status: a commit that cannot exist"
    else case (distance, upstream) of
      (Just _, Nothing) -> Left "git status: ahead and behind counts without an upstream"
      (Just _, _) | oid == "(initial)" -> Left "git status: ahead and behind counts without a commit"
      _ -> Right summary

data StatusFormat = StatusLines | StatusPaths deriving Eq

data StatusFile = TrackedFile Path StatusEntry | UnmergedFile Path | UntrackedFile Path | RenamedFile | IgnoredFile

-- | Branch, commit, upstream and distance.
data BranchHeaders = BranchHeaders ByteString ByteString (Maybe ByteString) (Maybe Distance)

parsePorcelain :: StatusFormat -> ByteString -> Either Trouble (BranchHeaders, [StatusFile])
parsePorcelain format output
  | B.null output || B.last output /= delimiter = Left "git status: incomplete records"
  | format == StatusLines && B.elem 0 output = Left "git status: unexpected record"
  | otherwise = do
      found@(BranchHeaders _ oid _ _) <- statusBranchHeaders format headers
      files <- mapM (statusFile format oid) entries
      return (found, files)
  where
    delimiter = if format == StatusLines then 10 else 0
    (headers, entries) = List.partition (B.isPrefixOf "# ") (B.split delimiter (B.init output))

statusBranchHeaders :: StatusFormat -> [ByteString] -> Either Trouble BranchHeaders
statusBranchHeaders format records = case (values "branch.head", values "branch.oid", values "branch.upstream", values "branch.ab") of
  ([branch], [oid], upstream, counts)
    | refName branch, validObjectId oid || (oid == "(initial)" && (format == StatusLines || branch `notElem` ["(detached)", "HEAD"]))
    , validUpstream upstream -> BranchHeaders branch oid (listToMaybe upstream) <$> distance counts
  _ -> Left "Git returned incomplete or invalid branch status"
  where
    headers = map (C.break (== ' ') . B.drop 2) records
    values key = [B.drop 1 rest | (name, rest) <- headers, name == key]
    refName name = not (B.null name) && B.all (\byte -> byte > 32 && byte /= 127) name
    validUpstream [] = True
    validUpstream [name] = refName name
    validUpstream _ = False
    distance [] = Right Nothing
    distance [value]
      | [a, b] <- C.split ' ' value, Just ahead <- signed '+' a, Just behind <- signed '-' b =
          Right (Just (Distance ahead behind))
    distance _ = Left "git status: unexpected ahead and behind counts"
    signed sign text = do
      (char, digits) <- C.uncons text
      if char == sign && decimal digits && B.length digits <= length (show (maxBound :: Int))
        then case C.readInteger digits of
          Just (number, "") | number <= toInteger (maxBound :: Int) -> Just (fromInteger number)
          _ -> Nothing
        else Nothing

statusFile :: StatusFormat -> ByteString -> ByteString -> Either Trouble StatusFile
statusFile format oid record = case B.splitAt 2 record of
  ("1 ", text) -> case statusFields 7 text of
    Just ([xy, sub, h, i, w, old, new], path)
      | [x, y] <- C.unpack xy, change x && change y, xy /= ".."
      , modes sub [h, i, w], objects [old, new], validPath path ->
          Right (TrackedFile path (StatusEntry x y (B.isPrefixOf "S" sub) i))
    _ -> unexpected
  ("u ", text) -> case statusFields 9 text of
    Just ([xy, sub, m1, m2, m3, w, h1, h2, h3], path)
      | xy `elem` ["DD", "AU", "UD", "UA", "DU", "AA", "UU"]
      , modes sub [m1, m2, m3, w], objects [h1, h2, h3], validPath path -> Right (UnmergedFile path)
    _ -> unexpected
  ("? ", path) | validPath path -> Right (UntrackedFile path)
  ("! ", path) | format == StatusLines, validPath path -> Right IgnoredFile
  ("2 ", text) | format == StatusLines -> case statusFields 8 text of
    Just ([xy, sub, h, i, w, old, new, score], paths)
      | [x, y] <- C.unpack xy, change x && change y, rename xy score
      , modes sub [h, i, w], objects [old, new]
      , [path, original] <- C.split '\t' paths, validPath path, validPath original -> Right RenamedFile
    _ -> unexpected
  _ -> unexpected
  where
    unexpected = Left "git status: unexpected record"
    change char = char `elem` (".MTADRC" :: String)
    validPath path = not (B.null path) && (format == StatusPaths || not (B.elem 9 path))
    modes sub fields = validSubmodule sub && all validMode fields
    objects ids@(first : _) = all (\object -> validObjectId object && B.length object == width) ids
      where width = B.length (if oid == "(initial)" then first else oid)
    objects [] = False
    rename xy score = case C.uncons score of
      Just (kind, digits) -> kind `elem` ("RC" :: String) && C.elem kind xy && validScore digits
      _ -> False

validSubmodule :: ByteString -> Bool
validSubmodule "N..." = True
validSubmodule sub = case C.unpack sub of
  ['S', c, m, u] -> c `elem` (".C" :: String) && m `elem` (".M" :: String) && u `elem` (".U" :: String)
  _ -> False

-- Only split the fixed fields. In both formats a name can start with a space.
statusFields :: Int -> ByteString -> Maybe ([ByteString], Path)
statusFields 0 text = Just ([], text)
statusFields remaining text = do
  let (field, rest) = C.break (== ' ') text
  if B.null field || B.null rest then Nothing else do
    (fields, path) <- statusFields (remaining - 1) (B.drop 1 rest)
    return (field : fields, path)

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

-- | Byte syntax common to a full ref from rev-parse and a tag name as
-- refs/tags/<name>. A native description may differ from the listing name.
validFullRef :: ByteString -> Bool
validFullRef ref = "refs/" `B.isPrefixOf` ref
  && not ("." `B.isSuffixOf` ref || ".." `B.isInfixOf` ref || "@{" `B.isInfixOf` ref)
  && all component (C.split '/' ref)
  where
    component name = not (B.null name || "." `B.isPrefixOf` name || ".lock" `B.isSuffixOf` name)
      && not (B.any forbidden name)
    forbidden byte = byte <= 32 || byte == 127 || B.elem byte "~^:?*[\\"

-- | @git rev-parse --local-env-vars@: the variables that belong to one repository. The five that decide which
-- repository, working tree, index and objects Git uses have to be among them.
parseVariableNames :: ByteString -> Either Trouble [ByteString]
parseVariableNames reply
  | B.null reply || B.last reply /= 10 = invalid
  | all variable names, Set.size (Set.fromList names) == length names, all (`elem` names) needed = Right names
  | otherwise = invalid
  where
    invalid = Left "Git returned an incomplete or invalid list of its variables"
    names = B.split 10 (B.init reply)
    needed = ["GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_OBJECT_DIRECTORY", "GIT_COMMON_DIR"]
    variable name = "GIT_" `B.isPrefixOf` name && B.length name > 4 && C.all (`elem` (['A' .. 'Z'] ++ ['0' .. '9'] ++ "_")) name

-- | @git tag --no-column --points-at@: one name on each line, or nothing.
parseTagList :: ByteString -> Either Trouble [ByteString]
parseTagList reply
  | B.null reply = Right []
  | B.last reply == 10, all (validFullRef . ("refs/tags/" <>)) names = Right names
  | otherwise = Left "Git returned an invalid exact-tag list"
  where names = B.split 10 (B.init reply)

parseExactTag :: ByteString -> Either Trouble ByteString
parseExactTag reply = case B.stripSuffix "\n" reply of
  Just name | validFullRef ("refs/tags/" <> name) -> Right name
  _ -> Left "Git did not name the exact tag"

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

validScore :: ByteString -> Bool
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
