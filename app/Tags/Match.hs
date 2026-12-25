-- | Keep the records in the file distinct from the rows in a scan. Path
-- spellings here are lossless (including GHC's escaped filesystem bytes).
module Tags.Match
  ( Directory(..), Observations, Evidence(..), Claims, claims, spelling, Match(..), match, keyOf, labelsOf
  , apply, replace, baseName ) where

import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import qualified Data.Set as S
import Dashboard (TagEdit(..))
import Publish.Text (pathBytes, pathString)
import System.FilePath (dropTrailingPathSeparator, isAbsolute, takeFileName)
import Tags.Format

data Directory = Directory { anchor :: FilePath, stamp :: Stamp }
  deriving (Eq, Show)

type Observations = Map FilePath (Either String Directory)

data Match = Known [Record] [String] | Reviewable [Record] | Conflict [Record] String
  deriving (Eq, Show)

keyOf :: Record -> FilePath
keyOf (Bound path _ _) = path
keyOf (Pending _ path _) = path

labelsOf :: Record -> [String]
labelsOf (Bound _ _ labels) = labels
labelsOf (Pending _ _ labels) = labels

baseName :: FilePath -> FilePath
baseName = takeFileName . dropTrailingPathSeparator

-- | All known owners are significant, even in a filtered scan. Include
-- unavailable paths as uncertainty, never as proof of absence.
type Owners = S.Set (Maybe Stamp)
type Claims = Map FilePath Owners

data Evidence = Evidence
  { currentScan :: Observations
  , savedPaths :: Observations
  , absolute :: Claims
  , basenames :: Claims
  }

spelling :: FilePath -> FilePath
spelling = pathString . pathBytes

-- The original scan, the fresh scan and the stored anchors are independent
-- witnesses. In particular a disappearing second owner does not free a name.
claims :: Observations -> Observations -> Observations -> [Record] -> Claims
claims roots current saved rows = M.fromListWith S.union $
  [(spelling p, S.singleton (either (const Nothing) (Just . stamp) seen))
  | source <- [roots,current,saved], (p,seen) <- M.toList source]
  ++ [(anchor d,S.singleton (Just (stamp d)))
     | source <- [roots,current,saved], Right d <- M.elems source]
  ++ [(p,S.singleton (Just s)) | Bound p s _ <- rows]

match :: [Record] -> Evidence -> Directory -> Match
match rows evidence = resolve
  where
    owners row = M.findWithDefault S.empty (spelling key) table
      where
        key = keyOf row
        table = if isAbsolute key then absolute evidence else basenames evidence
    indexed = M.fromListWith (++)
      [(s,[row]) | row <- reverse rows, Just s <- S.toList (owners row)]
    resolve dir = classify (stamp dir) (M.findWithDefault [] (stamp dir) indexed)
    classify current sources
      | any uncertain sources = Conflict sources "directory changed or unavailable"
      | any ambiguous sources = Conflict sources "more than one possible owner"
      | otherwise = case sources of
          [] -> Known [] []
          [Bound _ _ tags] -> Known sources tags
          [Pending _ _ []] -> Known sources []
          first : more | all ((== labelsOf first) . labelsOf) more -> Reviewable sources
                       | otherwise -> Conflict sources "different ordered tag lists"
      where
        ambiguous row = owners row /= S.singleton (Just current)
        observes p = case M.lookup p (savedPaths evidence) of
          Just (Right d) -> stamp d == current
          _ -> False
        uncertain (Bound p s _) = s /= current || not (observes p)
        uncertain (Pending _ p _) = isAbsolute p && not (observes p)

apply :: TagEdit -> [String] -> [String]
apply (AddTag tag) old | tag `elem` old = old
                       | otherwise = old ++ [tag]
apply (RemoveTag tag) old = filter (/= tag) old
apply ClearTags _ = []

-- Only an explicitly reviewed group or a single known source is replaced.
-- Other records (even empty ones) are retained in their original order.
replace :: [Record] -> [(Directory,[Record],[String])] -> [Record]
replace rows changes = kept ++ [Bound (anchor d) (stamp d) tags | (d,_,tags) <- changes]
  where
    keys = S.fromList [keyOf r | (_,sources,_) <- changes, r <- sources]
    kept = filter ((`S.notMember` keys) . keyOf) rows
