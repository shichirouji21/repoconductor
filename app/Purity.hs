module Purity
  ( getRepoName, filterMap, TableWidths(..), tableHeader, getPrint
  , displayStatusText, cellWidth, lineWidth, takeCells, getRepoColor
  , toLowerCase, parseTagLine, safeInit
  ) where

import qualified Data.Map as Map
import System.FilePath (dropTrailingPathSeparator, splitPath)
import Data.List (intercalate, isInfixOf)
import Data.Char (toLower)
import Publish.Text (Charset, pathBytes, showName)
import Static
import Types (RepoFilters(..), RepoMap, RepoStatus(..), JobState(..), jobLabel)

getRepoName :: FilePath -> String
getRepoName path =
  let parts = splitPath (dropTrailingPathSeparator path)
  in  last parts

filterMap :: RepoMap -> RepoFilters -> RepoMap
filterMap repos repoFilters =
  Map.filterWithKey (\key status -> applyFilters key status repoFilters) repos
  where
    applyFilters :: FilePath -> RepoStatus -> RepoFilters -> Bool
    applyFilters key status filters =
      let passesDirty = not (filterDirty filters) || (statusPulls status > 0 || statusPushes status > 0 || statusModified status > 0)
          passesName = matchesFilterText (filterName filters) (getRepoName key)
          passesBranch = matchesFilterText (filterBranch filters) (statusBranch status)
          passesTag = matchesFilterText (filterTag filters) (statusTags status)
      in  passesDirty && passesName && passesBranch && passesTag

matchesFilterText :: String -> String -> Bool
matchesFilterText filterText target = all matchesToken (words filterText)
  where
    loweredTarget = toLowerCase target
    matchesToken ('!':token) = null token || not (toLowerCase token `isInfixOf` loweredTarget)
    matchesToken token       = toLowerCase token `isInfixOf` loweredTarget

data TableWidths = TableWidths
  { nameCells :: Int
  , branchCells :: Int
  , countCells :: Int
  , tagCells :: Int
  }

tableHeader :: TableWidths -> String
tableHeader widths = cursive ++ tableLine widths
  [("", "Name"), ("", "Branch"), ("", "<-"), ("", "->"), ("", "M"), ("", "Job"), ("", "Tag")] ++ reset

getPrint :: Charset -> TableWidths -> String -> RepoStatus -> String
getPrint charset widths repoName status =
  let pulls = statusPulls status
      pushes = statusPushes status
      modified = statusModified status
      repoColor = getRepoColor pulls modified
      (jobColor, jobText) = renderJob (statusJob status)
      count n = if n == 0 then "" else show n
      behind = if pulls == 0 && pushes == 0 && modified == 0 then "ok" else count pulls
  in tableLine widths
       [ (repoColor, repoName)
       , (repoColor, displayStatusText charset (statusBranch status))
       , (if pulls == 0 then reset else green, behind)
       , (reset, count pushes)
       , (if modified == 0 then reset else red, count modified)
       , (jobColor, jobText)
       , (reset, displayStatusText charset (statusTags status))
       ] ++ reset

tableLine :: TableWidths -> [(String, String)] -> String
tableLine widths values =
  intercalate " " [color ++ cell size text | (size, (color, text)) <- zip sizes values, size > 0]
  where
    sizes = [nameCells widths, branchCells widths, countCells widths, countCells widths, countCells widths, 5, tagCells widths]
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
