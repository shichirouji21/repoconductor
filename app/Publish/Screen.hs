{-# LANGUAGE OverloadedStrings #-}

-- | What Commit & Push shows: the preview, the question and the report, as lines of text.
module Publish.Screen
  ( Answer(..), answerFor
  , previewLines, questionLine, noPublication
  , reportLines, outcomeLines, compactOutcome
  , identities
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import System.FilePath (dropTrailingPathSeparator, makeRelative, takeFileName)
import Publish.Model
import Publish.Text

data Answer = Confirm | SwitchUntracked | Cancel
  deriving (Eq, Show)

-- | What a key means at the question; the end of input is no consent. Without anything to publish there is nothing
-- to confirm.
answerFor :: Bool -> Maybe Char -> Answer
answerFor publishable key = case key of
  Just 'y' | publishable -> Confirm
  Just 'u'               -> SwitchUntracked
  _                      -> Cancel

-- | Preview reads can already have run configured helpers with side effects.
noPublication :: String
noPublication = "RepoConductor did not stage, commit or push."

-- | Names for repositories that differ whenever the repositories do: their paths below the scan root.
identities :: Charset -> FilePath -> [FilePath] -> [(FilePath, String)]
identities charset root directories = [(directory, name directory) | directory <- directories]
  where
    top = dropTrailingPathSeparator root
    name directory
      | dropTrailingPathSeparator directory == top = quoted (takeFileName top) ++ " (the scan root itself)"
      | otherwise                                  = quoted (makeRelative top directory)
    quoted = showRepository charset . pathBytes

-- | The preview. What will be changed comes last, so that it stands next to the question however long the rest is.
previewLines :: Charset -> Inclusion -> ByteString -> [(String, Decision)] -> [String]
previewLines charset inclusion message decisions =
  [ "Commit message: " ++ showName charset message, "Includes: " ++ policy, "" ]
  ++ section "Excluded from publication" [(name, reasons) | (name, decision) <- decisions, Just reasons <- [notPublished decision]]
  ++ section "Nothing to do"
       [ (name, ("in sync with its upstream as last fetched" ++ existing count) : leftOutLines charset leftOut)
       | (name, NothingToDo count leftOut) <- decisions ]
  ++ section "Will be changed" [(name, planLines charset plan) | (name, Publish plan) <- decisions]
  where
    policy = "all staged and unstaged changes to tracked files. Untracked files are "
      ++ (if inclusion == WithUntracked then "INCLUDED, ignored files are not." else "NOT included.")
    existing 0     = ""
    existing count = "; " ++ counted count "untracked file" ++ ", not included"
    notPublished decision = case decision of
      Refused reasons -> Just (labelled "refused: " (concatMap (reasonLines charset []) reasons))
      Skipped reason  -> Just (labelled "skipped: " (reasonLines charset [] reason))
      _               -> Nothing
    section title entries
      | null entries = []
      | otherwise    = (title ++ " (" ++ show (length entries) ++ "):") : concatMap (uncurry entryLines) entries ++ [""]

entryLines :: String -> [String] -> [String]
entryLines name details = ("  " ++ name) : map ("      " ++) details

labelled :: String -> [String] -> [String]
labelled label (first : rest) = (label ++ first) : rest
labelled label []             = [label]

-- | One plan. The paths of the commit are never shortened: they are what is being confirmed.
planLines :: Charset -> Plan -> [String]
planLines charset plan =
  (shortRef charset (planBranch plan) ++ " -> " ++ shortRef charset (planUpstream plan))
  : [ "pushes to: " ++ showName charset (maskAddress address) | differing, address <- planPushAddresses plan ]
  ++ commitLines
  ++ [ counted (planExisting plan) "existing local commit" ++ (if null (planChanges plan) then "" else ", published with it")
     | planExisting plan > 0 ]
  ++ [ counted (planUntracked plan) "untracked file" ++ ", not included" | planUntracked plan > 0 ]
  ++ leftOutLines charset (planLeftOut plan)
  where
    differing = planPushAddresses plan /= [planFetchAddress plan]
    commitLines
      | null (planChanges plan) = ["no new commit"]
      | otherwise = ("new commit, " ++ counted (length (planChanges plan)) "path" ++ ":")
                      : map (("  " ++) . changeLine charset) (planChanges plan)

changeLine :: Charset -> Change -> String
changeLine charset change = kind ++ showName charset (changePath change) ++ origin
  where
    kind = case changeKind change of
      Added       -> "added         "
      Modified    -> "modified      "
      Deleted     -> "deleted       "
      TypeChanged -> "type changed  "
    origin = if changeOrigin change == FromUntracked then "  (untracked)" else ""

leftOutLines :: Charset -> [LeftOut] -> [String]
leftOutLines charset leftOut = ["left out: " ++ showName charset path ++ "  (" ++ why reason ++ ")" | LeftOut path reason <- leftOut]
  where
    why NestedRepository     = "a Git repository of its own"
    why RemovedFromIndex     = "its removal from the index is staged"
    why BlockedByTrackedPath = "a tracked path that is gone from disk has this name"
    why IgnoredSubmodule     = "a submodule whose new commits Git is told to ignore"

-- | The question repeats what it is about: how many repositories, and which files.
questionLine :: Inclusion -> Int -> String
questionLine inclusion count
  | count == 0 = "Nothing to publish. " ++ switch ++ ", any other key = back: "
  | otherwise  = "Publish " ++ counted' count "repository" "repositories" ++ ", " ++ files ++ "? y = yes, " ++ switch
                   ++ ", any other key = cancel: "
  where
    files = if inclusion == WithUntracked then "untracked files included" else "tracked files only"
    switch = if inclusion == WithUntracked then "u = leave untracked files out" else "u = include untracked files"

reasonLines :: Charset -> [Address] -> Reason -> [String]
reasonLines charset addresses reason = case reason of
  Unreadable trouble      -> labelled "could not read its state: " (gitLines charset addresses trouble)
  NotItsOwnRepository top -> ["not a repository of its own; Git finds the one at " ++ showName charset top]
  Unmerged paths          -> [counted' (length paths) "path" "paths" ++ " with unresolved conflicts: " ++ listed paths]
  Unfinished (InProgress operation marker) -> [operationName operation ++ " in progress (" ++ C.unpack marker ++ ")"]
  HeadIsDetached          -> ["no branch is checked out (detached HEAD)"]
  NoCommitYet             -> ["it has no commit yet"]
  HasNoUpstream           -> ["its branch has no upstream"]
  UpstreamIsLocal ref     -> ["its upstream is a local branch, " ++ shortRef charset ref]
  UpstreamIsGone ref      -> ["its upstream " ++ shortRef charset ref ++ " is gone"]
  PushGoesElsewhere upstream destination ->
    [ "Git would push it " ++ (if B.null destination then "nowhere" else "to " ++ shortRef charset destination)
      ++ ", not to its upstream " ++ shortRef charset upstream ]
  RemoteIsMirror remote   -> ["its remote " ++ showName charset remote ++ " is a mirror and takes no single branch"]
  IsBehind count          -> ["behind its upstream by " ++ counted count "commit" ++ "; pull first"]
  where
    listed paths = foldr1 (\a b -> a ++ ", " ++ b) (map (showName charset) paths)

operationName :: Operation -> String
operationName operation = case operation of
  Merge                -> "merge"
  CherryPick           -> "cherry-pick"
  Revert               -> "revert"
  Rebase               -> "rebase"
  ApplyPatches         -> "git am"
  RebaseOrApplyPatches -> "rebase or git am"
  Sequence             -> "sequence of cherry-picks or reverts"
  Bisect               -> "bisect"

-- ---------------------------------------------------------------------------
-- The report

-- | One outcome per repository. The plan, where there was one, supplies the names and the secrets to mask.
reportLines :: Charset -> [(String, Maybe Plan, Outcome)] -> [String]
reportLines charset outcomes = "Commit & Push:" : concat
  [entryLines name (outcomeLines charset plan outcome) | (name, plan, outcome) <- outcomes]

outcomeLines :: Charset -> Maybe Plan -> Outcome -> [String]
outcomeLines charset plan outcome = case outcome of
  AsPreviewed (NothingToDo _ _)  -> ["nothing to do"]
  AsPreviewed (Refused reasons)  -> labelled "refused: " (concatMap reasonText reasons)
  AsPreviewed (Skipped reason)   -> labelled "skipped: " (reasonText reason)
  AsPreviewed (Publish _)        -> ["not carried out"]
  ChangedSince differences       ->
    "refused: changed since the preview" : map ("  " ++) (concatMap (differenceLines charset addresses) differences)
  NotStarted trouble             -> labelled "publication not started: " (said trouble)
  Published (Just commit) count  ->
    ["committed " ++ short commit ++ " and pushed to " ++ upstream ++ (if count > 0 then ", with " ++ existing count else "")]
  Published Nothing count        -> ["pushed " ++ existing count ++ " to " ++ upstream]
  NotCommitted trouble left      -> labelled "commit not created: " (said trouble) ++ stillInIndex left
  IndexUncertain prior trouble paths ->
    maybe ["commit not attempted, no push"] (outcomeLines charset plan) prior
    ++ labelled "index state uncertain: " (said trouble)
    ++ ["  these files may still be staged: " ++ names paths | not (null paths)]
  UncertainCommit trouble paths ->
    ["commit outcome unknown, no push"] ++ said trouble
    ++ ["  these files may still be staged: " ++ names paths | not (null paths)]
  CommitUnclear success headNow trouble staging ->
    [ "unclear: the commit command " ++ (if success then "reported success" else "failed")
      ++ ", HEAD was " ++ maybe "unknown" (short . planHead) plan ++ " and is " ++ maybe "unreadable" short headNow
      ++ "; nothing was pushed" ] ++ map ("  " ++) (said trouble)
    ++ stagingReadback "Index inspection (git diff-index): " staging
    ++ (if headNow == fmap planHead plan then stillInIndex left
          else ["  RepoConductor added these files to the index; they may still be staged: " ++ names left | not (null left)])
    where left = stagingCandidates staging
  NotPushed new failure distance ->
    [ case (new,failure) of
        (Just commit, PushFailed _) -> "committed " ++ short commit ++ ", push failed, remote state unknown"
        (Nothing, PushFailed _) -> "push failed, remote state unknown"
        (Just commit, _) -> "committed " ++ short commit ++ ", but NOT pushed; the commit is kept"
        (Nothing, _) -> "existing commits NOT pushed" ]
    ++ map ("  " ++) (failureLines failure)
    ++ either (\reason -> "  how far the branch is ahead could not be read" : readbackLines "Distance readback (git rev-list): " reason)
              (\count -> ["  " ++ aheadText count]) distance
    ++ ["  a later Commit & Push would offer this commit as an existing one" | HeldBack _ <- [failure], Just _ <- [new]]
  IncompleteIndexInput preceding trouble staging -> indexLines "incomplete index input: " preceding trouble staging
  IndexFailed preceding trouble staging ->
    indexLines (maybe "index add failed: " (const "index cleanup failed: ") preceding) preceding trouble staging
  Broken trouble                 -> labelled "RepoConductor failed here; check this repository yourself: " (said trouble)
  where
    addresses = maybe [] planAddresses plan
    several = maybe False ((> 1) . length . planPushAddresses) plan
    upstream = maybe "its upstream" (shortRef charset . planUpstream) plan
    existing count = counted count "existing commit"
    indexLines label preceding trouble staging =
      maybe ["commit not attempted; nothing was pushed"] (outcomeLines charset plan) preceding
      ++ labelled label (said trouble)
      ++ case staging of
           Staged [] -> ["  none of the affected paths is staged"]
           Staged paths -> ["  affected paths still staged: " ++ names paths]
           PossiblyStaged paths reason ->
             readbackLines "Index readback (git ls-files): " reason
               ++ ["  could not read the index; affected paths may be staged: " ++ names paths]
    short = shortCommit
    said = gitLines charset addresses
    readbackLines label reason = case said reason of
      [] -> []
      lines' -> map ("  " ++) (labelled label lines')
    stagingReadback label (PossiblyStaged _ reason) = readbackLines label reason
    stagingReadback _ (Staged _) = []
    reasonText = reasonLines charset addresses

    stillInIndex left =
      ["  Git refused to take the added files out of the index again; still there: " ++ names left | not (null left)]
    names paths = foldr1 (\a b -> a ++ ", " ++ b) (map (showName charset) paths)

    aheadText count = "the branch is " ++ counted count "commit" ++ " ahead of " ++ upstream
      ++ (if several then "; that cannot tell which addresses were updated" else "")

    failureLines failure = case failure of
      PushFailed trouble ->
        (if several then "updates may be partial, check every destination" else "check the destination before retrying") : said trouble
      HeldBack found     -> "it is not what was confirmed, so it was not pushed:" : concatMap (obstacleLines charset addresses) found

-- | The compact display names the actual outcome and its own evidence.
-- The preceding commit's prose is never used to explain an incomplete feed.
compactOutcome :: Charset -> Maybe Plan -> Outcome -> (String, [String])
compactOutcome charset plan outcome = case outcome of
  AsPreviewed _ -> ("Not attempted", [])
  ChangedSince differences -> ("Refused after the preview", concatMap (differenceLines charset addresses) differences)
  Published new count ->
    (maybe ("Pushed " ++ counted count "existing commit") (\commit -> "Committed " ++ shortCommit commit ++ " and pushed") new, [])
  NotCommitted trouble left ->
    ("Commit not created" ++ if null left then "" else " | " ++ counted (length left) "path" ++ " still staged",
     gitLines charset addresses trouble)
  IndexUncertain prior why _ ->
    (maybe "Index uncertain, no commit" (const "Cleanup uncertain, no push") prior, gitLines charset addresses why)
  UncertainCommit why _ -> ("Commit outcome unknown, no push", gitLines charset addresses why)
  CommitUnclear success headNow _ _ ->
    ("Commit unclear, no push", [case headNow of
      Nothing -> "HEAD could not be read"
      Just now | success && Just now == fmap planHead plan -> "Git reported success, HEAD stayed unchanged"
      Just _ | not success -> "HEAD moved after Git reported failure"
      Just _ -> "The commit result and HEAD disagreed"])
  NotPushed new failure _ ->
    let heading = maybe "Existing commits NOT pushed" (const "Committed but NOT pushed") new
    in case failure of
         HeldBack obstacles -> (heading ++ " | held back", concatMap (obstacleLines charset addresses) obstacles)
         PushFailed trouble ->
           let effect = maybe "" (const "Committed, ") new
               uncertainty = if maybe False ((> 1) . length . planPushAddresses) plan
                 then "possible partial updates" else "remote state unknown"
           in (effect ++ "push failed, " ++ uncertainty, gitLines charset addresses trouble)
  IncompleteIndexInput preceding trouble staging ->
    indexCommand (maybe "Incomplete add feed" (const "Incomplete cleanup feed") preceding) trouble staging
  IndexFailed preceding trouble staging ->
    indexCommand (maybe "Index add failed, no commit" (const "Index cleanup failed, no commit") preceding) trouble staging
  NotStarted trouble -> ("Publication not started", gitLines charset addresses trouble)
  Broken trouble -> ("RepoConductor failed here", gitLines charset addresses trouble)
  where
    addresses = maybe [] planAddresses plan
    indexCommand phase trouble staging = (phase ++ " | " ++ effect, gitLines charset addresses trouble)
      where effect = case staging of
              Staged [] -> "none staged"
              Staged paths -> show (length paths) ++ " still staged"
              PossiblyStaged paths _ -> show (length paths) ++ " may be staged"

shortCommit :: CommitId -> String
shortCommit = C.unpack . B.take 10

obstacleLines :: Charset -> [Address] -> Obstacle -> [String]
obstacleLines charset addresses obstacle = case obstacle of
  OtherBranchCheckedOut branch -> ["now checked out: " ++ maybe "no branch" (shortRef charset) branch]
  BranchPointsElsewhere commit -> ["the branch now points at " ++ shortCommit commit]
  OtherParents parents         -> ["the commit follows " ++ (if null parents then "nothing" else unwords (map shortCommit parents))
                                    ++ ", not the confirmed HEAD"]
  UnconfirmedPaths changes     -> "not confirmed:" : map (("  " ++) . changeLine charset) changes
  OtherAddresses now           -> "the push would now go to:" : map (("  " ++) . showName charset . maskAddress) now
  CannotCheck trouble          -> labelled "could not check: " (gitLines charset addresses trouble)

differenceLines :: Charset -> [Address] -> Difference -> [String]
differenceLines charset addresses difference = case difference of
  NowDecided (NothingToDo _ _)  -> ["there is nothing to do any more"]
  NowDecided (Refused reasons)  -> concatMap (reasonLines charset addresses) reasons
  NowDecided (Skipped reason)   -> reasonLines charset addresses reason
  NowDecided (Publish _)        -> []
  NowOnBranch branch            -> ["now on branch " ++ shortRef charset branch]
  HeadNowAt commit              -> ["HEAD is now " ++ shortCommit commit]
  UpstreamNow ref               -> ["the upstream is now another one, " ++ shortRef charset ref]
  UpstreamNowAt commit          -> ["the upstream is now at " ++ shortCommit commit]
  PushesNowTo now               -> "the push would now go to:" : map (("  " ++) . showName charset . maskAddress) now
  ExistingNow count             -> [counted count "existing local commit" ++ " now"]
  PathsNow appeared gone        -> map (("now also: " ++) . changeLine charset) appeared
                                     ++ map (("no longer: " ++) . changeLine charset) gone
  LeftOutNow leftOut            -> if null leftOut then ["nothing is left out any more"] else leftOutLines charset leftOut

-- | What Git, a hook or a remote said, without secrets and without power over the terminal.
gitLines :: Charset -> [Address] -> Trouble -> [String]
gitLines charset addresses = showText charset . maskAddressesIn . maskSecrets addresses

shortRef :: Charset -> Ref -> String
shortRef charset ref = showName charset (foldr strip ref ["refs/heads/", "refs/remotes/"])
  where strip prefix name = maybe name id (B.stripPrefix prefix name)

counted :: Int -> String -> String
counted count thing = counted' count thing (thing ++ "s")

counted' :: Int -> String -> String -> String
counted' count one many = show count ++ " " ++ (if count == 1 then one else many)
