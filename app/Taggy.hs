-- | Observe once for the dashboard. For an edit, work only from the latest
-- complete file under the writer lock, keeping the original scan identities.
module Taggy
  ( Scan, View, scan, discover, verify, load, edit, editView
  , Review, review, describe, adopt, adoptView, tagPath ) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.Char (isAscii, toLower)
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import Data.List (intercalate)
import qualified Data.Set as S
import System.FilePath ((</>), isAbsolute, dropTrailingPathSeparator, takeDirectory)
import Dashboard (TagEdit)
import OS (getConfigPath)
import Publish.Git (asBytes, fileName)
import Publish.Text (pathBytes, pathString)
import Tags.Format
import Tags.Match
import Tags.Native
import Tags.Store

type Scan = Observations
type View = Map FilePath (Either String [String])

tagPath :: IO FilePath
tagPath = getConfigPath ("repoconductor" </> "tags.shi")

observe :: IO a -> IO (Either String a)
observe action = do
  result <- try action
  return $ either (Left . showError) Right result
  where showError e = show (e :: IOException)

discover :: FilePath -> IO (Either String Directory)
discover path = observe $ do
  first <- fingerprint path
  resolved <- realPath path
  identity <- fingerprint resolved
  latest <- fingerprint path
  unless (first == identity && latest == identity) $
    fail "directory changed during discovery"
  Directory <$> (pathString <$> asBytes resolved) <*> pure identity

scan :: [FilePath] -> IO Scan
scan paths = traverse discover (M.fromList [(p,p) | p <- paths])

-- Discovery failures never turn into new identities in this dashboard.
checked :: Scan -> Observations -> FilePath -> Either String Directory
checked roots now p = do
  original <- at roots
  latest <- at now
  if latest == original then Right original else Left "directory changed. Rescan before using tags"
  where at m = M.findWithDefault (Left "not in the original scan") p m

verify :: Scan -> FilePath -> IO (Either String ())
verify roots p = do
  now <- discover p
  return (() <$ checked roots (M.singleton p now) p)

-- A saved path is a sequence of bytes, not a string to be re-encoded in
-- today's locale. Preserve original record keys even for byte aliases.
observeStore :: Scan -> Store -> IO Evidence
observeStore roots store = do
  let rows = records store
      paths = S.fromList (filter isAbsolute (map keyOf rows))
      names = S.fromList [spelling name | Pending _ name _ <- rows, not (isAbsolute name)]
      saved p = do
        native <- fileName (pathBytes p)
        maybe (return (Left "cannot decode saved path")) discover native
  known <- traverse saved (M.fromSet id paths)
  current <- scan (M.keys roots)
  let allPaths = claims roots current known rows
  names' <- basenameClaims allPaths names
  return (Evidence current known allPaths names')

-- Check spelling variants in the actual parent of each candidate. Textual
-- similarity only narrows the probes. It is never a positive match. An
-- inaccessible probe cannot make an uncertain negative filter look safe.
basenameClaims :: Claims -> S.Set FilePath -> IO Claims
basenameClaims paths names = do
  let exact = M.mapKeysWith S.union baseName paths
      (ascii,other) = S.partition (all isAscii) names
      byCase = M.fromListWith (++) [(map toLower name,[name]) | name <- S.toList ascii]
      alternatives name
        | all isAscii name = M.findWithDefault [] (map toLower name) byCase ++ S.toList other
        | otherwise = S.toList names
      variants = [(name, path, owners) | (path,owners) <- M.toList paths
                 , name <- alternatives (baseName path), name /= baseName path, name `notElem` [".",".."]]
      probe (name,path,owners) = do
        let sibling = takeDirectory (dropTrailingPathSeparator path) </> name
        native <- fileName (pathBytes sibling)
        result <- case native of
          Nothing -> return (Left "cannot decode sibling name")
          Just p -> observe $ do
            found <- entry p
            case found of
              Nothing -> return Nothing
              Just _ -> Just <$> fingerprint p
        return (name, case result of
          Right (Just s) | S.member (Just s) owners -> owners
          Left _ -> S.insert Nothing owners
          _ -> S.empty)
  case S.null names of
    True -> return M.empty
    False -> M.unionWith S.union exact . M.fromListWith S.union <$> mapM probe variants


parse :: Maybe ByteString -> IO Store
parse Nothing = return (Store False [])
parse (Just bytes) = either fail return (decodeStore bytes)

project :: Scan -> Store -> IO View
project roots store = do
  now <- observeStore roots store
  let resolve = match (records store) now
      row p _ = do
        dir <- checked roots (currentScan now) p
        case resolve dir of
          Known _ tags -> Right tags
          Reviewable _ -> Left "old tags need review in T"
          Conflict _ why -> Left (why ++ ". Check the records in T")
  return (M.mapWithKey row roots)

load :: FilePath -> Scan -> IO View
load path roots = do
  result <- observe (readStore path >>= parse >>= project roots)
  return $ either (\why -> M.map (const (Left why)) roots) id result

-- Consent names the exact file, destination and ordered sources. A user
-- reading a preview owns no lock, even if they leave the question open.
data Review = Review (Maybe ByteString) FilePath Directory [Record] deriving (Eq, Show)

describe :: Review -> [String]
describe (Review _ path dir sources) =
  ["Bind these unconfirmed records to " ++ show path ++ "?", "Resolved directory " ++ show (anchor dir)]
  ++ map show sources
  ++ ["Keep one ordered list. Save an exact backup before replacing the file."]

proposal :: Scan -> Store -> Evidence -> Maybe ByteString -> FilePath -> Either String Review
proposal roots store now raw p = do
  dir <- checked roots (currentScan now) p
  case match (records store) now dir of
    Reviewable sources -> Right (Review raw p dir sources)
    Conflict sources why -> Left (why ++ ". Reconcile offline. " ++ intercalate ", " (map show sources))
    Known _ _ -> Left "no old tags to review for this directory"

review :: FilePath -> Scan -> FilePath -> IO (Either String Review)
review path roots p = observe $ do
  raw <- readStore path
  store <- parse raw
  now <- observeStore roots store
  either fail return (proposal roots store now raw p)

data Intent = Edit [FilePath] TagEdit | Adopt Review

type Changes = [(Directory,[Record],[String])]

decide :: Intent -> Scan -> Store -> Evidence -> Maybe ByteString -> Either String Changes
decide (Adopt consent@(Review _ p dir sources)) roots store now raw = do
  fresh <- proposal roots store now raw p
  unless (fresh == consent) (Left "tag records changed. Review them again")
  case sources of
    first : _ -> Right [(dir,sources,labelsOf first)]
    [] -> Left "no records to review"
decide (Edit targets action) roots store now _ = do
  targets' <- traverse (checked roots (currentScan now)) targets
  let unique = M.elems (M.fromList [(stamp dir,dir) | dir <- targets'])
      resolve = match (records store) now
      change dir = case resolve dir of
        Known sources old ->
          let new = apply action old
          in Right [(dir,sources,new) | old /= new]
        Reviewable _ -> Left "review old tags in T before editing"
        Conflict _ why -> Left (why ++ ". Reconcile the tag records offline")
  concat <$> traverse change unique

edit :: (Stage -> IO ()) -> FilePath -> Scan -> [FilePath] -> TagEdit -> IO Result
edit tell path roots targets action = fst <$> editView tell path roots targets action

editView :: (Stage -> IO ()) -> FilePath -> Scan -> [FilePath] -> TagEdit -> IO (Result, Maybe View)
editView _ _ _ [] _ = return (Unchanged, Nothing)
editView tell path roots targets action = save tell path roots (Edit targets action)

adopt :: (Stage -> IO ()) -> FilePath -> Scan -> Review -> IO Result
adopt tell path roots consent = fst <$> adoptView tell path roots consent

adoptView :: (Stage -> IO ()) -> FilePath -> Scan -> Review -> IO (Result, Maybe View)
adoptView tell path roots consent = save tell path roots (Adopt consent)

save :: (Stage -> IO ()) -> FilePath -> Scan -> Intent -> IO (Result, Maybe View)
save tell path roots intent = do
  snapshot <- newIORef Nothing
  result <- transact tell path $ \raw -> do
    store <- parse raw
    let resolve = do
          now <- observeStore roots store
          either fail return (decide intent roots store now raw)
    changes <- resolve
    if null changes then writeIORef snapshot (Just store) >> return Nothing else do
      let updated = replace (records store) changes
          migrating = legacy store || any pending [row | (_,sources,_) <- changes, row <- sources]
          pending Pending{} = True
          pending _ = False
          check = do
            current <- resolve
            unless (current == changes) $ fail "tag ownership changed. Review the selection again"
            let selected = case intent of
                  Edit paths _ -> paths
                  Adopt (Review _ p _ _) -> [p]
            mapM_ (\p -> verify roots p >>= either fail return) selected
      bytes <- either fail return (encodeStore updated)
      writeIORef snapshot (Just (Store False updated))
      return (Just (Change bytes migrating check))
  case result of
    NotSaved _ -> return (result, Nothing)
    _ -> do
      view <- readIORef snapshot >>= traverse (project roots)
      return (result, view)
