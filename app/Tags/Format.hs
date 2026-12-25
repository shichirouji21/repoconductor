-- | The store retains every source record. A dashboard projection cannot be
-- used to serialize it, even when the dashboard has no active filters.
module Tags.Format
  ( Origin(..), Stamp(..), Record(..), Store(..), decodeStore, encodeStore ) where

import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C
import Data.Char (isSpace, ord)
import Data.Int (Int64)
import Data.List (isPrefixOf)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Word (Word64)
import Publish.Text (pathBytes, pathString)
import Text.Read (readMaybe)

data Origin = Slash | Tuple deriving (Eq, Ord, Read, Show)

-- | Device, inode and birth time (seconds, nanoseconds). Read unbounded
-- integers so an out-of-range value cannot wrap into a valid identity.
data Stamp = Stamp Integer Integer Integer Integer deriving (Eq, Ord, Read, Show)

data Record
  = Pending Origin FilePath [String]
  | Bound FilePath Stamp [String]
  deriving (Eq, Ord, Read, Show)

data Store = Store { legacy :: Bool, records :: [Record] } deriving (Eq, Show)

header :: String
header = "RepoConductor tags 1"

-- | Both old writers used LF after every entry. Only the versioned format
-- can detect loss of a whole final record, via its mandatory trailer.
decodeStore :: ByteString -> Either String Store
decodeStore bytes = do
  case C.unsnoc bytes of
    Just (_, c) | c /= '\n' -> Left "incomplete tags file (missing final LF)"
    _ -> Right ()
  text <- either (const (Left "invalid UTF-8 in tags file")) Right (T.decodeUtf8' bytes)
  case map T.unpack (T.lines text) of
    first : rest | first == header -> case reverse rest of
      trailer : reversed | trailer == "End " ++ show (length reversed) ->
        Store False <$> checked versioned 2 (reverse reversed)
      _ -> Left "incomplete tags file or wrong record count"
    rows -> Store True <$> checked historical 1 rows
  where
    versioned line = case readMaybe line of
      Just entry | show entry == line -> Right entry
      _ -> Left "invalid versioned tag record"

-- | Only the exact ASCII Show representation is valid in a versioned file.
-- Validate the complete output before handing it to the publisher.
encodeStore :: [Record] -> Either String ByteString
encodeStore entries = do
  let bytes = C.pack (unlines (header : map show entries ++ ["End " ++ show (length entries)]))
  parsed <- decodeStore bytes
  unless (parsed == Store False entries) (Left "tag records did not round trip")
  Right bytes

-- | Old path spellings are evidence. Even distinct spellings for the same
-- path bytes must survive until ownership and label conflicts are resolved.
checked :: (String -> Either String Record) -> Int -> [String] -> Either String [Record]
checked parse = go Set.empty
  where
    go _ _ [] = Right []
    go seen n (line:rest) = do
      (entry, key) <- either (Left . location) Right $ do
        entry <- parse line
        key <- validate entry
        when (Set.member key seen) (Left "duplicate tag key")
        Right (entry, key)
      (entry :) <$> go (Set.insert key seen) (n + 1) rest
      where location reason = "tags file line " ++ show n ++ ": " ++ reason

-- | A complete tuple wins even when it could also be a slash record. Never
-- reinterpret a damaged tuple or versioned record as a name and some labels.
historical :: String -> Either String Record
historical line = case readMaybe line of
  Just (key, labels) -> Right (Pending Tuple key labels)
  Nothing -> case break (== '/') line of
    (key, '/':values) -> Right (Pending Slash key (filter (not . null) (fields values)))
    _ -> Left "invalid, ambiguous or unsupported tag record"

-- A closed plain name such as (team) is distinguishable. An opening
-- delimiter followed by tuple or list syntax needs offline recovery.
structured :: String -> Bool
structured key = case dropWhile (\c -> isSpace c || c == '\xfeff') key of
  '(' : more -> ambiguous ')' more
  '[' : more -> ambiguous ']' more
  '{' : more -> ambiguous '}' more
  '"' : _ -> True
  name -> "RepoConductor tags" `isPrefixOf` name || case span (not . isSpace) name of
    ("Pending", _:_) -> True
    ("Bound", _:_) -> True
    _ -> False
  where
    ambiguous close more = case break (== close) more of
      (name, _:_) | not (null name) && all (`notElem` "(\"[{,") name -> False
      _ -> True

fields :: String -> [String]
fields value = case break (== '/') value of
  (first, '/':rest) -> first : fields rest
  (lastField, _) -> [lastField]

validate :: Record -> Either String FilePath
validate entry = do
  let (key, labels) = case entry of
        Pending _ name values -> (name, values)
        Bound name _ values -> (name, values)
  unless (not (null key) && '\NUL' `notElem` key) (Left "invalid tag key")
  unless (all (all validChar) (key : labels)) (Left "invalid character escape in tags")
  case entry of
    Pending Slash _ _ -> do
      when (structured key) (Left "ambiguous or unsupported tag record")
      unless (all slashField (key : labels)) (Left "invalid slash record")
    Pending Tuple _ _ ->
      unless (absolute key || '/' `notElem` key) (Left "expected a basename or absolute tag path")
    Bound _ stamp _ -> do
      unless (canonical key && pathString (pathBytes key) == key) (Left "invalid bound tag path")
      unless (validStamp stamp) (Left "invalid directory identity")
  Right key
  where
    absolute ('/':_) = True
    absolute _ = False
    canonical "/" = True
    canonical ('/':rest) = all (`notElem` ["", ".", ".."]) (fields rest)
    canonical _ = False
    slashField field = not (null field) && all (\c -> c /= '/' && c /= '\n' && not (surrogate c)) field
    -- GHC represents each undecodable path byte as U+DC80..U+DCFF.
    validChar c = not (surrogate c) || (ord c >= 0xdc80 && ord c <= 0xdcff)
    surrogate c = ord c >= 0xd800 && ord c <= 0xdfff

validStamp :: Stamp -> Bool
validStamp (Stamp device inode seconds nanos) =
  device >= 0 && device <= unsignedMax && inode > 0 && inode <= unsignedMax
  && seconds > 0 && seconds <= toInteger (maxBound :: Int64)
  && nanos >= 0 && nanos < 1000000000
  where unsignedMax = toInteger (maxBound :: Word64)
