module Purity
  ( getRepoName, usesTags, tagCaption, filterMap, selectionLine, TableWidths(..), tableHeader, getPrint, shareCells
  , displayStatusText, showCount, cellWidth, lineWidth, takeCells, getRepoColor
  , toLowerCase, parseTagLine, safeInit
  ) where

import qualified Data.Map as Map
import System.FilePath (dropTrailingPathSeparator, splitPath)
import Data.List (intercalate, isInfixOf)
import qualified Data.List as List
import Data.Char (toLower)
import Publish.Text (Charset, pathBytes, showName)
import Reading
import Static
import Types (RepoFilters(..), RepoMap, RepoStatus(..), unavailableTags, JobState(..), jobLabel)

getRepoName :: FilePath -> String
getRepoName path =
  let parts = splitPath (dropTrailingPathSeparator path)
  in  last parts

usesTags :: RepoFilters -> Bool
usesTags = any (/= "!") . words . filterTag

tagCaption :: RepoStatus -> String
tagCaption status = case unavailableTags status of
  Nothing -> intercalate "|" (statusTags status)
  Just _ -> "?"

filterMap :: RepoMap -> RepoFilters -> RepoMap
filterMap repos repoFilters =
  Map.filterWithKey (\key status -> applyFilters key status repoFilters) repos
  where
    applyFilters :: FilePath -> RepoStatus -> RepoFilters -> Bool
    applyFilters key status filters =
      let passesDirty = not (filterDirty filters) || not (measuredOk (statusObservation status))
          passesName = matchesFilterText (filterName filters) (getRepoName key)
          passesBranch = matchesFilterText (filterBranch filters) (branchText (statusObservation status))
          passesTag = not (usesTags filters) || unavailableTags status == Nothing && matchesFilterText (filterTag filters) (tagCaption status)
      in  passesDirty && passesName && passesBranch && passesTag

-- | What the next action would apply to, said before it is chosen. Dirty can select repositories for which nothing
-- current says that they differ from an upstream.
selectionLine :: RepoMap -> RepoFilters -> String
selectionLine repos repoFilters =
  "Selected: " ++ show (Map.size selected) ++ " of " ++ show (Map.size repos) ++ " repositories"
    ++ if filterDirty repoFilters && uncompared > 0
         then ". Dirty includes " ++ show uncompared ++ " without a current comparison." else "."
  where
    selected = filterMap repos repoFilters
    uncompared = Map.size (Map.filter (not . comparedNow . statusObservation) selected)

matchesFilterText :: String -> String -> Bool
matchesFilterText filterText target = all matchesToken (words filterText)
  where
    loweredTarget = toLowerCase target
    matchesToken ('!':token) = null token || not (toLowerCase token `isInfixOf` loweredTarget)
    matchesToken token       = toLowerCase token `isInfixOf` loweredTarget

data TableWidths = TableWidths
  { numberCells :: Int
  , nameCells :: Int
  , branchCells :: Int
  , statusCells :: Int
  , countCells :: Int
  , tagCells :: Int
  }

tableHeader :: TableWidths -> String
tableHeader widths = cursive ++ tableLine widths
  [("", "#"), ("", "Name"), ("", "Branch"), ("", "Status"), ("", "<-"), ("", "->"), ("", "M"), ("", "Job"), ("", "Tag")] ++ reset

getPrint :: Charset -> TableWidths -> Int -> String -> RepoStatus -> String
getPrint charset widths scanNumber repoName status =
  let observation = statusObservation status
      pulls = behindCell observation
      modified = changedCell observation
      repoColor = getRepoColor (counted pulls) (counted modified)
      (jobColor, jobText) = renderJob (statusJob status)
  in tableLine widths
       [ (reset, show scanNumber)
       , (repoColor, repoName)
       , (repoColor, displayStatusText charset (branchText observation))
       , (toneColor (statusTone observation), fst (statusLabel (statusCells widths) observation))
       , (if counted pulls == 0 then reset else green, showCount pulls)
       , (reset, showCount (aheadCell observation))
       , (if counted modified == 0 then reset else red, showCount modified)
       , (jobColor, jobText)
       , (reset, displayStatusText charset (tagCaption status))
       ] ++ reset
  where
    counted cell = case cell of
      Counted number -> number
      _              -> 0
    toneColor tone = case tone of
      Good     -> green
      Plain    -> reset
      Doubtful -> yellow
      Urgent   -> red

-- | A dash where there is nothing to count against, and a question mark where nothing was measured.
showCount :: CountCell -> String
showCount cell = case cell of
  Counted 0      -> ""
  Counted number -> show number
  NotApplicable  -> "-"
  Unknown        -> "?"

-- | Shares the cells of a row among its columns: each demand in turn raises its column to a width, as far as there are
-- cells left.
shareCells :: Ord column => Int -> [(column, Int)] -> Map.Map column Int
shareCells room = fst . List.foldl' grant (Map.empty, max 0 room)
  where
    grant (given, left) (column, width) =
      let has = Map.findWithDefault 0 column given
          more = max 0 (min left (width - has))
      in (Map.insert column (has + more) given, left - more)

tableLine :: TableWidths -> [(String, String)] -> String
tableLine widths values =
  intercalate " " [color ++ cell size text | (size, (color, text)) <- zip sizes values, size > 0]
  where
    sizes = [numberCells widths, nameCells widths, branchCells widths, statusCells widths, countCells widths, countCells widths, countCells widths, 5, tagCells widths]
    cell size text =
      let shown | lineWidth text <= size = text
                | size >= 4 = takeCells (size - 3) text ++ "..."
                | otherwise = takeCells size text
      in shown ++ replicate (size - lineWidth shown) ' '

displayStatusText :: Charset -> String -> String
displayStatusText charset value = if null value then "" else showName charset (pathBytes value)

cellWidth :: Char -> Int
cellWidth char = if char <= '\x7f' then 1 else 2

lineWidth :: String -> Int
lineWidth = sum . map cellWidth

takeCells :: Int -> String -> String
takeCells _ [] = []
takeCells room (char : more)
  | room >= cells = char : takeCells (room - cells) more
  | otherwise = []
  where cells = cellWidth char

renderJob :: JobState -> (String, String)
renderJob JobIdle      = (reset, "")
renderJob JobPending   = (yellow, jobLabel JobPending)
renderJob JobRunning   = (yellow, jobLabel JobRunning)
renderJob JobOk        = (green, jobLabel JobOk)
renderJob JobWarn      = (yellow, jobLabel JobWarn)
renderJob (JobErr _)   = (red, "err")

getRepoColor :: Int -> Int -> String
getRepoColor pullsVal modifiedVal
  | pullsVal > 0 && modifiedVal > 0 = yellow
  | pullsVal > 0                    = green
  | modifiedVal > 0                 = red
  | otherwise                       = reset

toLowerCase :: String -> String
toLowerCase = map toLower

parseTagLine :: String -> (FilePath, String)
parseTagLine line =
  case break (== '/') line of
    (key, _:rest) -> (key, dropWhile (== '\"') $ takeWhile (/= '\"') rest)
    _ -> (line, "core")

safeInit :: String -> String
safeInit [] = []
safeInit xs = init xs
