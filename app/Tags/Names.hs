-- | Historical basenames have no parent. Use the actual directory entries
-- next to known paths to test alternative spellings. A second link reaching
-- the same destination does not show that two names are equivalent.
module Tags.Names (basenameClaims, combine) where

import Control.Exception (IOException, try)
import Data.Char (toLower)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import FileNames (fileName)
import qualified Exclusions as X
import Publish.Text (pathBytes)
import System.FilePath ((</>), dropTrailingPathSeparator, takeDirectory)
import System.Posix.Files (deviceID, fileID, isDirectory, isSymbolicLink)
import System.Posix.Types (DeviceID, FileID)
import Tags.Match
import Tags.Store (entry)

type Entry = (DeviceID,FileID)
type Entries = M.Map FilePath Entry

-- A failed alternate lookup is different from a missing sibling. A known
-- file, or an unrelated symlink, cannot be a directory entry of the scan.
probe :: X.Rules -> FilePath -> FilePath -> IO (Either IOException (Maybe Entry))
probe rules parent name = try $ do
  native <- fileName (pathBytes (parent </> name))
  path <- maybe (fail "cannot decode sibling name") return native
  X.requireFile rules X.FollowLink path
  found <- entry path
  return $ case found of
    Just s | isDirectory s || isSymbolicLink s -> Just (deviceID s,fileID s)
    _ -> Nothing

type Parent = (Claims, Entries, S.Set FilePath)

-- Only positive equivalence at this parent can add a physical owner. A
-- missing competing name that resolves to the same entry *here* can block
-- adoption, but can never confer that other directory's identity.
combine :: S.Set FilePath -> [Parent] -> Claims
combine wanted parents = M.unionsWith S.union (map local parents)
  where
    missing = missingNames parents
    local (claimsHere, entries, failed) = M.fromListWith S.union (found ++ uncertain)
      where
        actual = M.fromListWith S.union
          [(identity,owners) | (name,owners) <- M.toList claimsHere, Just identity <- [M.lookup name entries]]
        lost = S.fromList [identity | name <- S.toList missing, Just identity <- [M.lookup name entries]]
        found = [(name,if S.member identity lost then S.insert Nothing owners else owners)
                | (name,identity) <- M.toList entries, S.member name wanted
                , Just owners <- [M.lookup identity actual]]
        -- This is a conservative refusal, never evidence to adopt a name.
        uncertain = [(name,S.insert Nothing owners) | name <- S.toList (S.intersection wanted failed)
                     , (key,owners) <- M.toList claimsHere, map toLower key == map toLower name]

missingNames :: [Parent] -> S.Set FilePath
missingNames parents = S.fromList
  [name | (ownersHere,entries,_) <- parents, (name,owners) <- M.toList ownersHere
        , M.notMember name entries || S.member Nothing owners || S.size owners > 1]

-- Probe each spelling once per parent, even for hundreds of nearby rows.
-- Only a parent with a positive match needs the extra collision check.
basenameClaims :: X.Rules -> Claims -> S.Set FilePath -> IO Claims
basenameClaims rules paths names
  | S.null names = return M.empty
  | otherwise = do
      let groups = M.fromListWith (M.unionWith S.union)
            [(takeDirectory (dropTrailingPathSeparator p),M.singleton (baseName p) owners)
            | (p,owners) <- M.toList paths, ordinary (baseName p)]
          look parent keys = do
            answers <- traverse (probe rules parent) (M.fromSet id (S.filter ordinary keys))
            return (M.mapMaybe (either (const Nothing) id) answers,
                    M.keysSet (M.filter (either (const True) (const False)) answers))
          observe parent group = do
            (actual,failed) <- look parent (S.union names (M.keysSet group))
            return (group,actual,failed)
          addMissing missing parent previous@(group,actual,failed)
            | M.null (M.restrictKeys actual names) = return previous
            | otherwise = do
                let extra = S.difference missing (S.union names (M.keysSet group))
                (more,_) <- look parent extra
                return (group,M.union actual more,failed)
      current <- M.traverseWithKey observe groups
      parents <- M.traverseWithKey (addMissing (missingNames (M.elems current))) current
      let exact = M.mapKeysWith S.union baseName paths
      return (M.restrictKeys (M.unionWith S.union exact (combine names (M.elems parents))) names)
  where
    ordinary name = name `notElem` ["", ".", "..", "/"]
