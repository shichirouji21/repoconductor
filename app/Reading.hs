-- | What the dashboard knows about a repository, and what follows from it: whether it is in order, how it is described
-- and what the filters compare with. Nothing here asks Git. A missing number stays missing.
module Reading
  ( Reading(..), HeadState(..), Comparison(..), Observation(..)
  , settle, lastReading, measuredOk, comparedNow
  , branchText, statusFacts, statusLabel, statusDetail, Tone(..), statusTone
  , CountCell(..), behindCell, aheadCell, changedCell
  ) where

import Data.ByteString (ByteString)
import Data.List (intercalate, nub, sortOn)
import Publish.Model (Distance(..), InProgress(..), Operation(..))
import Publish.Text (pathString)

-- | How the checked-out branch compares with its upstream, as last fetched.
data Comparison
  = Compared Distance
  | NoUpstreamSet
  | CannotCompare             -- ^ an upstream is configured, and Git has no commit to compare with
  deriving (Eq, Show)

data HeadState
  = BornBranch ByteString Comparison
  | UnbornBranch ByteString
  | DetachedHead (Maybe ByteString)   -- ^ with the exact tag that Git names
  deriving (Eq, Show)

-- | One complete successful measurement. It is replaced as a whole or kept as a whole.
data Reading = Reading
  { readingHead       :: !HeadState
  , readingChanged    :: !Int         -- ^ status entries, the untracked and unmerged ones included
  , readingUnmerged   :: !Int
  , readingOperations :: ![InProgress]
  } deriving (Eq, Show)

data Observation
  = NotRead                   -- ^ no measurement was tried
  | NeverRead                 -- ^ every measurement so far has failed
  | Current Reading           -- ^ the last measurement tried succeeded
  | Stale Reading             -- ^ the last one tried failed; this is the last that succeeded
  deriving (Eq, Show)

-- | What a finished measurement leaves behind.
settle :: Maybe Reading -> Observation -> Observation
settle (Just reading) _ = Current reading
settle Nothing before = maybe NeverRead Stale (lastReading before)

lastReading :: Observation -> Maybe Reading
lastReading observation = case observation of
  Current reading -> Just reading
  Stale reading   -> Just reading
  _               -> Nothing

-- | The one rule behind the word @ok@. The Dirty filter shows everything else.
measuredOk :: Observation -> Bool
measuredOk (Current (Reading (BornBranch _ (Compared (Distance 0 0))) 0 0 [])) = True
measuredOk _ = False

-- | Whether there is a current comparison with an upstream, whatever it says.
comparedNow :: Observation -> Bool
comparedNow (Current reading) | BornBranch _ (Compared _) <- readingHead reading = True
comparedNow _ = False

-- | The branch column, which is also what the branch filter compares with. Nothing before the first reading.
branchText :: Observation -> String
branchText observation = case readingHead <$> lastReading observation of
  Nothing                         -> ""
  Just (BornBranch name _)        -> pathString name
  Just (UnbornBranch name)        -> pathString name
  Just (DetachedHead (Just tag))  -> pathString tag
  Just (DetachedHead Nothing)     -> "HEAD"

-- | Short facts for the status column, the most urgent first. Counts have columns of their own, so a change is named
-- only when nothing else is.
statusFacts :: Observation -> [String]
statusFacts observation = case observation of
  NotRead         -> ["not read"]
  NeverRead       -> ["failed"]
  Current reading -> if null (deviations reading) then ["ok"] else deviations reading
  Stale reading   -> "stale" : deviations reading

deviations :: Reading -> [String]
deviations reading
  | null named = ["changed" | readingChanged reading > 0]
  | otherwise  = named
  where
    named = map operationName (operationsOf reading)
      ++ ["unmerged " ++ show (readingUnmerged reading) | readingUnmerged reading > 0]
      ++ comparison
    comparison = case readingHead reading of
      BornBranch _ (Compared (Distance 0 0)) -> []
      BornBranch _ (Compared (Distance _ 0)) -> ["ahead"]
      BornBranch _ (Compared (Distance 0 _)) -> ["behind"]
      BornBranch _ (Compared _)              -> ["diverged"]
      BornBranch _ NoUpstreamSet             -> ["no upstream"]
      BornBranch _ CannotCompare             -> ["upstream ?"]
      UnbornBranch _                         -> ["no commit"]
      DetachedHead (Just _)                  -> ["at tag"]
      DetachedHead Nothing                   -> ["detached"]

-- | The facts that fit into so many cells, and whether that is all of them. Dots stand for what was left out.
statusLabel :: Int -> Observation -> (String, Bool)
statusLabel room observation
  | length whole <= room = (whole, True)
  | otherwise = (foldr const first shorter, False)
  where
    facts = statusFacts observation
    whole = intercalate ", " facts
    first = concat (take 1 facts) ++ "..."
    shorter = [text | count <- [length facts - 1, length facts - 2 .. 1]
                    , let text = intercalate ", " (take count facts) ++ "...", length text <= room]

-- | The same in words and with every number, for the details.
statusDetail :: Observation -> String
statusDetail observation = case observation of
  NotRead         -> "not read yet"
  NeverRead       -> "failed, nothing is known"
  Current reading -> (if measuredOk observation then "ok: " else "") ++ inWords reading
  Stale reading   -> "stale, last known: " ++ inWords reading

inWords :: Reading -> String
inWords reading = intercalate ", " $
  [operationName operation ++ " in progress" | operation <- operationsOf reading]
  ++ [show (readingUnmerged reading) ++ " unmerged" | readingUnmerged reading > 0]
  ++ [comparison, if readingChanged reading == 0 then "no local changes" else show (readingChanged reading) ++ " changed"]
  where
    comparison = case readingHead reading of
      BornBranch _ (Compared (Distance ahead behind)) -> show ahead ++ " ahead, " ++ show behind ++ " behind"
      BornBranch _ NoUpstreamSet -> "no upstream configured"
      BornBranch _ CannotCompare -> "the configured upstream cannot be compared"
      UnbornBranch _             -> "no commit yet"
      DetachedHead (Just _)      -> "detached HEAD at an exact tag"
      DetachedHead Nothing       -> "detached HEAD without an exact tag"

-- | What contains another operation comes first: a rebase picks commits one by one.
operationsOf :: Reading -> [Operation]
operationsOf reading = sortOn rank (nub [operation | InProgress operation _ <- readingOperations reading])
  where
    rank :: Operation -> Int
    rank operation = case operation of
      Rebase -> 0; ApplyPatches -> 1; RebaseOrApplyPatches -> 2; Merge -> 3; CherryPick -> 4; Revert -> 5
      Sequence -> 6; Bisect -> 7

operationName :: Operation -> String
operationName operation = case operation of
  Merge -> "merge"
  CherryPick -> "cherry-pick"
  Revert -> "revert"
  Rebase -> "rebase"
  ApplyPatches -> "am"
  RebaseOrApplyPatches -> "rebase/am"
  Sequence -> "sequencer"
  Bisect -> "bisect"

-- | Colour only repeats what the label says.
data Tone = Good | Plain | Doubtful | Urgent
  deriving (Eq, Show)

statusTone :: Observation -> Tone
statusTone observation = case observation of
  Current reading
    | measuredOk observation -> Good
    | readingUnmerged reading > 0 || not (null (readingOperations reading)) -> Urgent
    | otherwise -> Plain
  _ -> Doubtful

-- | A count column says a number only where there is one. Zero stays blank, as the status column says what it means.
data CountCell = Counted Int | NotApplicable | Unknown
  deriving (Eq, Show)

behindCell, aheadCell, changedCell :: Observation -> CountCell
behindCell = distanceCell behindBy
aheadCell = distanceCell aheadBy
changedCell = maybe Unknown (Counted . readingChanged) . lastReading

distanceCell :: (Distance -> Int) -> Observation -> CountCell
distanceCell part observation = case readingHead <$> lastReading observation of
  Nothing -> Unknown
  Just (BornBranch _ (Compared distance)) -> Counted (part distance)
  Just _ -> NotApplicable
