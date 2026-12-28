-- | Observe once for the dashboard. For an edit, work only from the latest
-- complete file under the writer lock, keeping the original scan identities.
module Taggy
  ( Scan(..), Observations, View, scan, scanWith, discover, discoverWith, verify, load, initialView, edit, editView
  , Review, review, reviewView, describe, adopt, adoptView, tagPath ) where

import Control.Exception (IOException, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import Data.List (intercalate)
import Data.Maybe (catMaybes)
import qualified Data.Set as S
import System.FilePath ((</>), isAbsolute)
import Dashboard (TagEdit)
import qualified Exclusions as X
import OS (getConfigPath)
import FileNames (asBytes, fileName)
import Publish.Text (pathBytes, pathString)
import Tags.Format
import Tags.Match
import Tags.Names (basenameClaims)
import Tags.Native
import Tags.Store

-- Keep confirmed spelling evidence for unbound sources, not their labels.
-- A rescan alone discards the original directory observations.
data Scan = Scan
  { exclusions :: X.Rules
  , pruned :: S.Set FilePath
  , discovered :: Observations
  , priorNames :: Claims
  , priorPaths :: Claims
  }
type View = Map FilePath (Either String [String])

tagPath :: IO FilePath
tagPath = getConfigPath ("repoconductor" </> "tags.shi")

observe :: IO a -> IO (Either String a)
observe action = do
  result <- try action
  return $ either (Left . showError) Right result
  where showError e = show (e :: IOException)

discover :: FilePath -> IO (Either String Directory)
discover = discoverWith X.none

discoverWith :: X.Rules -> FilePath -> IO (Either String Directory)
discoverWith rules path = observe $ do
  X.requireFile rules X.FollowLink path
  first <- fingerprint path
  resolved <- realPath path
  X.require rules resolved
  identity <- fingerprint resolved
  X.requireFile rules X.FollowLink path
  latest <- fingerprint path
  unless (first == identity && latest == identity) $
    fail "directory changed during discovery"
  Directory <$> (pathString <$> asBytes resolved) <*> pure identity

scan :: [FilePath] -> IO Scan
scan = scanWith X.none

scanWith :: X.Rules -> [FilePath] -> IO Scan
scanWith rules paths = do
  roots <- traverse (discoverWith rules) (M.fromList [(p,p) | p <- paths])
  return (Scan rules S.empty roots M.empty M.empty)

-- Discovery failures never turn into new identities in this dashboard.
checked :: Scan -> Observations -> FilePath -> Either String Directory
checked roots now p = do
  original <- at (discovered roots)
  latest <- at now
  if latest == original then Right original else Left "directory changed. Rescan before using tags"
  where at m = M.findWithDefault (Left "not in the original scan") p m

verify :: Scan -> FilePath -> IO (Either String ())
verify roots p = do
  now <- discoverWith (exclusions roots) p
  return (() <$ checked roots (M.singleton p now) p)

-- A saved path is a sequence of bytes, not a string to be re-encoded in
-- today's locale. Preserve original record keys even for byte aliases.
observeStore :: Scan -> Store -> IO Evidence
observeStore roots store = do
  let rows = records store
      paths = S.fromList (filter isAbsolute (map keyOf rows))
      names = S.fromList [spelling name | Pending _ name _ <- rows, not (isAbsolute name)]
      rules = exclusions roots
      -- A differently named link to a pruned owner must not make its
      -- destination's basename unique. Negative evidence cannot confer
      -- ownership. Only an admitted fingerprint can supply a stamp.
      inspect p = do
        scope <- X.inspect rules p
        case scope of
          Left why -> return (Left why, Nothing)
          Right (True, alias) -> return (Left X.refusal, alias)
          Right (False, alias) -> do
            result <- discoverWith rules p
            return (result, either (const alias) (const Nothing) result)
      saved p = do
        native <- fileName (pathBytes p)
        maybe (return (Left "cannot decode saved path", Nothing)) inspect native
  savedChecks <- traverse saved (M.fromSet id paths)
  rowChecks <- traverse inspect (M.mapWithKey const (discovered roots))
  configured <- X.spellings rules
  let current = M.map fst rowChecks
      known = M.map fst savedChecks
      aliases = catMaybes (map snd (M.elems savedChecks ++ M.elems rowChecks))
  -- An omitted owner cannot free a historical name for adoption. Include
  -- explicit descendants even when discovery pruned a higher directory.
  let unavailable = M.fromList [(spelling p, S.singleton Nothing)
                               | p <- aliases ++ configured ++ S.toList (pruned roots)]
      fresh = M.unionWith S.union unavailable (claims (discovered roots) current known rows)
      pathsNow = M.unionWith S.union fresh (M.restrictKeys (priorPaths roots) (S.map spelling paths))
  namesNow <- basenameClaims rules pathsNow names
  let combined = M.unionWith S.union namesNow (M.restrictKeys (priorNames roots) names)
  return (Evidence current known pathsNow combined)

parse :: Maybe ByteString -> IO Store
parse Nothing = return (Store False [])
parse (Just bytes) = either fail return (decodeStore bytes)

project :: Scan -> Store -> IO (Scan,View)
project roots store = projection roots store <$> observeStore roots store

projection :: Scan -> Store -> Evidence -> (Scan,View)
projection roots store now =
  let resolve = match (records store) now
      row p _ = do
        dir <- checked roots (currentScan now) p
        case resolve dir of
          Known _ tags -> Right tags
          Reviewable _ -> Left "old tags need review in T"
          Conflict _ why -> Left (why ++ ". Check the records in T")
      pending = S.fromList [spelling p | Pending _ p _ <- records store, isAbsolute p]
      frozen = roots { priorNames = basenames now, priorPaths = M.restrictKeys (absolute now) pending }
  in (frozen,M.mapWithKey row (discovered roots))

load :: FilePath -> Scan -> IO View
load path roots = snd <$> initialView path roots

initialView :: FilePath -> Scan -> IO (Scan,View)
initialView path roots = viewOf roots (readStore (X.startupConfig (exclusions roots)) path >>= parse)

-- An observation failure after publication cannot turn a completed
-- write into a failed one. Keep the evidence, with labels unavailable.
viewOf :: Scan -> IO Store -> IO (Scan,View)
viewOf roots readCurrent = do
  result <- observe (readCurrent >>= project roots)
  return $ either (\why -> (roots,M.map (const (Left why)) (discovered roots))) id result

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
review path roots p = snd <$> reviewView path roots p

-- The decision offered to the user and every row in the dashboard must
-- describe the same file and the same owner observations, even on refusal.
reviewView :: FilePath -> Scan -> FilePath -> IO ((Scan,View), Either String Review)
reviewView path roots p = do
  result <- observe $ do
    raw <- readStore (X.startupConfig (exclusions roots)) path
    store <- parse raw
    now <- observeStore roots store
    return (projection roots store now, proposal roots store now raw p)
  return $ case result of
    Left why -> ((roots,M.map (const (Left why)) (discovered roots)),Left why)
    Right answer -> answer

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

editView :: (Stage -> IO ()) -> FilePath -> Scan -> [FilePath] -> TagEdit -> IO (Result, Maybe (Scan,View))
editView _ _ _ [] _ = return (Unchanged, Nothing)
editView tell path roots targets action = save tell path roots (Edit targets action)

adopt :: (Stage -> IO ()) -> FilePath -> Scan -> Review -> IO Result
adopt tell path roots consent = fst <$> adoptView tell path roots consent

adoptView :: (Stage -> IO ()) -> FilePath -> Scan -> Review -> IO (Result, Maybe (Scan,View))
adoptView tell path roots consent = save tell path roots (Adopt consent)

save :: (Stage -> IO ()) -> FilePath -> Scan -> Intent -> IO (Result, Maybe (Scan,View))
save tell path roots intent = do
  snapshot <- newIORef Nothing
  -- A competitor can appear at just one of the two decisions and
  -- disappear before the dashboard reads again. Keep claims for pending
  -- records, never proposed labels or a replacement for the scan owner.
  observed <- newIORef roots
  let scoped = X.active (exclusions roots)
      config = X.startupConfig (exclusions roots)
  result <- transact config tell path $ \raw -> do
    store <- parse raw
    let resolve = do
          seen <- readIORef observed
          now <- observeStore seen store
          when scoped (writeIORef observed $! fst (projection seen store now))
          either fail return (decide intent seen store now raw)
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
  seen <- readIORef observed
  view <- case result of
    NotSaved _ | scoped -> Just <$> initialView path seen
               | otherwise -> return Nothing
    _ -> readIORef snapshot >>= traverse (\store -> viewOf seen (checkStore config path >> return store))
  return (result, view)
