{-# LANGUAGE BangPatterns #-}

-- | Dashboard keys only change a view. Clamp page numbers again when
-- rendering with the current terminal size.
module Navigation (View(..), navigate, controls, compactControls, PageCount, pageFrame, wrap, screenRows, fitLines, stripColors) where

import Purity (cellWidth, lineWidth)
import Static (header, mainOptions)

data View = Overview | Details Int | Journal Int deriving (Eq, Show)

navigate :: View -> Char -> Maybe View
navigate view key = case (view, key) of
  (Details _, 'd') -> Just Overview
  (Journal _, 'j') -> Just Overview
  (_, 'd') -> Just (Details 1)
  (_, 'j') -> Just (Journal 1)
  (Details n, 'n') -> Just (Details (n + 1))
  (Details n, 'p') -> Just (Details (max 1 (n - 1)))
  (Journal n, 'n') -> Just (Journal (n + 1))
  (Journal n, 'p') -> Just (Journal (max 1 (n - 1)))
  _ -> Nothing

-- Never split an accelerator from its caption. The caller has already
-- reserved the last row for the cursor.
controls :: Int -> Int -> [String]
controls width room
  | width >= 10 && length full <= max 1 (room - 2) = full
  | width >= 3 && length short <= room = short
  | otherwise = take room (wrap width "fautdjq")
  where
    full = pack width ", " mainOptions
    short = compactControls width

compactControls :: Int -> [String]
compactControls width = pack width " " (map (take 3) mainOptions)

pack :: Int -> String -> [String] -> [String]
pack _ _ [] = []
pack width separator (x:xs) = go x xs
  where
    go row [] = [row]
    go row (item:rest)
      | lineWidth longer <= width = go longer rest
      | otherwise = row : go item rest
      where longer = row ++ separator ++ item

-- A count is reusable only for another page of the very same view.
-- No rendered lines or previous state are stored in it.
data PageCount = PageCount !Int !Int !Int

pageFrame :: Int -> Int -> View -> Maybe PageCount -> [String] -> (View, Maybe PageCount, [String])
pageFrame width room view previous content
  | null candidates = (clamp 1, Nothing, fitLines width room (["Resize" | room > length menu] ++ menu))
  | otherwise = (clamp page, Just $! PageCount width room lastPage, heading ++ shown ++ footer)
  where
    (title, requested, clamp, key) = case view of
      Journal n -> ("Journal", n, Journal, "j")
      Details n -> ("Details", n, Details, "d")
      Overview -> ("Dashboard", 1, const Overview, "")
    menu = controls width room
    -- Fix the page geometry before walking a potentially very large
    -- body. Budget even the widest decimal header without counting the
    -- wrapped lines first and keeping them all alive until display.
    widest = maxBound :: Int
    label a b = title ++ " " ++ show a ++ "/" ++ show b
    hint = "(N)ext, (P)revious, " ++ key ++ " to return"
    full = [header, "", label widest widest, ""]
    small = [label widest widest]
    shortHint = "n/p  " ++ key ++ " back"
    -- The dashboard menu alone can fit but leave no room for a page.
    -- Keep full captions whenever they fit with the title, hint and body.
    layouts = [(full, "" : hint : menu), (full, hint : menu), (small, hint : menu),
               (small, shortHint : menu)]
           ++ [(small, shortHint : compactControls width) | width >= 3]
    available (top, bottom) = room - screenRows width (top ++ bottom)
    candidates = filter ((> 0) . available) layouts
    (topLines,footer) = case candidates of
      layout:_ -> layout
      [] -> ([],menu)
    capacity = max 1 (available (topLines, footer))
    (lastPage, shown) = case previous of
      Just (PageCount w h count) | width == w && room == h ->
        (count, take capacity (drop ((page - 1) * capacity) content))
      _ -> selectPage capacity requested content
    page = max 1 (min lastPage requested)
    heading = if length topLines > 1 then [header,"",label page lastPage,""] else [label page lastPage]


-- Force the page spine as we pass it. Until we reach the requested
-- page the latest one is the fallback in case the terminal grew.
selectPage :: Int -> Int -> [String] -> (Int, [String])
selectPage capacity requested = go 0 []
  where
    go !n kept [] = (max 1 n, kept)
    go !n kept remaining =
      let (next,rest) = splitAt capacity remaining
          !current = if n < max 1 requested then length next `seq` next else kept
      in go (n + 1) current rest

screenRows :: Int -> [String] -> Int
screenRows width = sum . map (length . wrap width . stripColors)

fitLines :: Int -> Int -> [String] -> [String]
fitLines _ remaining _ | remaining <= 0 = []
fitLines _ _ [] = []
fitLines width remaining (line : rest)
  | used <= remaining = line : fitLines width (remaining - used) rest
  | otherwise = []
  where used = screenRows width [line]

-- | Conservative cell widths for viewport budgeting. ANSI colors in table rows
-- are accounted for separately, while command output has already been escaped.
wrap :: Int -> String -> [String]
wrap width = split
  where
    split text = let (line, rest) = go 0 text
                 in line : if null rest then [] else split rest
    go _ [] = ([], [])
    go used text@(char : rest)
      | used > 0 && used + cells > width = ([], text)
      | otherwise = let (before, after) = go (used + cells) rest in (char : before, after)
      where cells = cellWidth char

stripColors :: String -> String
stripColors ('\ESC' : '[' : rest) = stripColors (drop 1 (dropWhile (/= 'm') rest))
stripColors (char : rest) = char : stripColors rest
stripColors [] = []
