{-# LANGUAGE OverloadedStrings #-}

-- | Which submodules a Fetch, Pull or Switch can start a transport in.
--
-- Git decides that by settings on every level. The rules here were measured with Git 2.56.1 and Apple's Git 2.50.1. A
-- store counts as reached unless a setting is known to keep Git out. What .gitmodules says is not known: the commit that
-- a Fetch brings can say something else, and Git then goes by that one.
module GitReach (Settings, Store(..), reached) where

import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isAscii, toLower)
import Data.List (sortOn, stripPrefix)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Dashboard (RepoAction(..))

-- | The effective settings of one repository, the last of several being the one that counts.
type Settings = [(ByteString, Maybe ByteString)]

-- | Where a repository keeps its data: its own directory first, then the one it shares with other worktrees. Its
-- submodules lie below either of them, in modules/NAME. Its settings, if they can be read. Nothing follows from those
-- that cannot, neither for it nor for the submodules in it.
data Store = Store { places :: [FilePath], readable :: Maybe Settings } deriving (Eq, Show)

effective :: Store -> Settings
effective = fromMaybe [] . readable

-- | What holds for the submodules of one repository: none is fetched, all are whatever they say themselves, or each goes
-- by its own settings.
data Below = Closed | Forced | Each deriving Eq

reached :: RepoAction -> Store -> [Store] -> [Store]
reached action top stores = case action of
  Fetch -> filter (fst . visit) stores
  Pull -> filter (fst . visit) stores
  -- A checkout starts a transport only for objects that a partial clone lacks.
  _ -> filter lazily stores
  where
    start | action == Pull && switch "submodule.recurse" top == Just True = Forced
          | otherwise = own top
    own store = case switch "fetch.recursesubmodules" store <|> switch "submodule.recurse" store of
      Just False -> Closed
      Just True -> Forced
      Nothing -> Each

    visit store = case sortOn (length . snd) (owners store) of
      -- It lies somewhere else, so its name is not known.
      [] -> (start /= Closed, if start == Forced then Forced else own store)
      (owner, name) : _ ->
        let (there, below) = maybe (True, start) visit owner
        in case below of
             _ | not there -> (False, Closed)
             Closed -> (False, Closed)
             Forced -> (True, Forced)
             Each | named name (maybe top id owner) == Just False -> (False, Closed)
                  | otherwise -> (True, own store)

    owners store =
      [ (owner, name)
      | (owner, from) <- (Nothing, places top) : [(Just other, places other) | other <- stores], place <- from
      , Just name@(_:_) <- [stripPrefix (place ++ "/modules/") (concat (take 1 (places store)))] ]
    -- Settings are bytes and paths are not. A name that could differ is not looked up.
    named name store | all isAscii name = switch ("submodule." <> C.pack name <> ".fetchrecursesubmodules") store
                     | otherwise = Nothing

lazily :: Store -> Bool
lazily store = isNothing (readable store) || isJust (lookup "extensions.partialclone" (effective store)) ||
  or [True | (key, _) <- effective store, "remote." `B.isPrefixOf` key, ".promisor" `B.isSuffixOf` key]

-- A value that is no clear "no" counts as a "yes", as on-demand does.
switch :: ByteString -> Store -> Maybe Bool
switch key store = case [value | (name, value) <- effective store, name == key] of
  [] -> Nothing
  found -> Just (maybe True ((`notElem` ["", "0", "false", "no", "off"]) . C.map toLower) (last found))
