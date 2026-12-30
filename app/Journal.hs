{-# LANGUAGE BangPatterns #-}

-- | The command which was executed, the work which settled and the
-- bounded projection kept between invocations have different lifetimes.
module Journal
  ( History, empty, Command, command, Work(..), Outcome(..), report, stateOf
  , record, render, sizes, allocate, streamLimit, commandLimit
  ) where

import Capture
import Dashboard
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (mapAccumL)
import Data.Word (Word64)
import Navigation (wrap)
import Publish.Text (Charset, pathBytes, showName, showText)
import System.Exit (ExitCode(..))

-- Work is transient. A duration is recorded only by a returning worker.
data Work = Work (Maybe Word64) Outcome (Maybe String)
data Outcome = Observed CommandResult | Refused String | Interrupted | Unstarted | Unknown String

data History = History !Int ![Invocation]
data Invocation = Invocation !Int !Command ![Target]
data Command = Command !ByteString !Bool
data Target = Target !FilePath !(Maybe Word64) !Conclusion !(Maybe String)
data Conclusion = ExitedWith !ExitCode !Channel !Channel | NoExit !String
data Channel = Channel !StreamEnd !Bool !Bool ![Piece]
data Piece = Portion !ByteString | Sample !Int !Bool !ByteString | Gap

empty :: History
empty = History 0 []

commandLimit, streamLimit, invocationLimit :: Int
commandLimit = 4096
streamLimit = 4 * 1024 * 1024
invocationLimit = 3

-- A character occupies at least one byte. Never encode the unbounded
-- suffix for the display, or keep a slice backed by the execution input.
command :: String -> Command
command text = Command (B.copy (B.take commandLimit prefix)) (B.length prefix > commandLimit)
  where prefix = pathBytes (take (commandLimit + 1) text)

stateOf :: Work -> ReportResult
stateOf (Work _ result problem) = case (result, problem) of
  (Observed (Exited ExitSuccess captured), Nothing)
    | any ((/= Complete) . streamEnd) [capturedOut captured, capturedErr captured] -> SucceededWithWarning
    | otherwise -> Succeeded
  _ -> Failed

reason :: Outcome -> String
reason (Observed (LaunchFailed why)) = "Could not start: " ++ why
reason (Observed (NoProgram why)) = "Could not start: " ++ why
reason (Refused why) = "Refused before launch: " ++ why
reason Interrupted = "Interrupted because the batch stopped. Effects unknown"
reason Unstarted = "Not started because the batch stopped"
reason (Unknown why) = "Outcome unknown: " ++ why
reason (Observed (Exited _ _)) = "Direct exit observed"

-- These reports can outlive every related Journal entry. Force their
-- fields now so a lazy list cannot retain the command or a whole batch.
report :: Charset -> Work -> Report
report charset work@(Work _ result problem) = detached withProblem
  where
    raw = case result of
      Observed observed@(Exited ExitSuccess captured) ->
        let base = commandReport charset "Manual" observed
            warnings = captureWarnings base
            success = "Exited successfully (capture incomplete)"
            facts = success : warnings
            incomplete = any ((/= Complete) . streamEnd) [capturedOut captured, capturedErr captured]
        in if incomplete then Report "Manual" SucceededWithWarning facts facts
             [operationCause "Succeeded (capture incomplete)"] [] warnings
           else Report "Manual" Succeeded [] [] [] [] []
      Observed observed@Exited{} -> commandReport charset "Manual" observed
      _ -> let line = safe charset (reason result)
           in Report "Manual" Failed [line] [] [operationCause line] [] []
    withProblem = case problem of
      Nothing -> raw
      Just why ->
        let line = "RepoConductor " ++ safe charset why
            known = ["Exited successfully" | Observed (Exited ExitSuccess _) <- [result]]
            retained = if null (detail raw) then summary raw else detail raw
        in raw { resultState = stateOf work, summary = line : known ++ summary raw
               , detail = retained ++ known ++ [line], explanations = operationCause line : explanations raw }

safe :: Charset -> String -> String
safe charset = unwords . showText charset . pathBytes

forceString :: String -> ()
forceString = foldl' (\() c -> c `seq` ()) ()

detached :: Report -> Report
detached value =
  let forceLines = foldl' (\() line -> forceString line) ()
      forceCause () (Cause source rank text) = source `seq` rank `seq` forceString text
  in resultState value `seq` forceString (operation value) `seq`
     foldl' (\() field -> forceLines (field value)) () [summary, detail, outcomeFacts, captureWarnings] `seq`
     foldl' forceCause () (explanations value) `seq` value

-- Water filling by whole bytes. Small streams return their unused share.
-- Ties for the last bytes follow scan order, stdout before stderr.
allocate :: Int -> [Int] -> [Int]
allocate budget demands
  | sum demands <= budget = demands
  | otherwise = snd (mapAccumL grant (budget - cost level) demands)
  where
    cost cap = sum (map (min cap) demands)
    search low high
      | high - low <= 1 = low
      | cost mid <= budget = search mid high
      | otherwise = search low mid
      where mid = low + (high - low) `div` 2
    level = search 0 (maximum (0:demands) + 1)
    grant spare wanted
      | wanted > level && spare > 0 = (spare - 1, level + 1)
      | otherwise = (spare, min wanted level)

-- Capture's edge pieces include complete lines that the sample buffer
-- may also hold. Do not present them as new occurrences. Other samples
-- are explicitly identified, including ones overlapping a cut line.
pieces :: Stream -> [Piece]
pieces stream = case streamDisplayPieces stream of
  [front, back] -> Portion front : Gap :
    [Sample (sampleOffset s) (sampleHasGap s) (sampleText s) | s <- streamExtraSamples stream] ++ [Portion back]
  rest -> map Portion rest

pieceSize :: Piece -> Int
pieceSize Gap = 0
pieceSize (Portion bytes) = B.length bytes
pieceSize (Sample _ _ bytes) = B.length bytes

demand :: Stream -> Int
demand = sum . map pieceSize . pieces

strictList :: [a] -> [a]
strictList = foldr (\x xs -> x `seq` xs `seq` (x:xs)) []

retain :: Int -> Stream -> Channel
retain budget stream = Channel ending (streamTruncated stream) (demand stream > budget) (strictList saved)
  where
    ending = case streamEnd stream of
      ReadFailed why -> forceString why `seq` ReadFailed why
      other -> other
    saved = keep budget (pieces stream)
    keep _ [] = []
    keep n _ | n <= 0 = []
    keep n (part:more) = copy part : keep (n - pieceSize part) more
      where
        bytes = B.copy . B.take n
        copy Gap = Gap
        copy (Sample at gap text) = Sample at gap (bytes text)
        copy (Portion text) = Portion (bytes text)

pair :: [Int] -> [(Int,Int)]
pair (a:b:rest) = (a,b) : pair rest
pair _ = []

record :: Command -> [(FilePath,Work)] -> History -> (History,String)
record cmd results (History previous past) =
  let !retained = History number (strictList (take invocationLimit (latest:past)))
  in forceString message `seq` (retained, message)
  where
    number = previous + 1
    streams (Work _ (Observed (Exited _ c)) _) = [capturedOut c, capturedErr c]
    streams _ = []
    needs (_,w) = case streams w of
      [a,b] -> [demand a, demand b]
      _ -> [0,0]
    demands = concatMap needs results
    allowances = pair (allocate streamLimit demands)
    latest = Invocation number cmd (strictList (zipWith save allowances results))
    save (out,err) (path, Work duration result problem) =
      let conclusion = case result of
            Observed (Exited code c) -> ExitedWith code (retain out (capturedOut c)) (retain err (capturedErr c))
            _ -> let why = reason result in forceString why `seq` NoExit why
      in maybe () forceString problem `seq` maybe () (`seq` ()) duration `seq` Target path duration conclusion problem
    succeeded = length [() | (_,w) <- results, stateOf w /= Failed]
    incomplete = length [() | (_,w) <- results, any ((/= Complete) . streamEnd) (streams w)]
    shortened = length [() | (_,w) <- results, any streamTruncated (streams w)]
    problems = length results - succeeded
    message = "Manual #" ++ show number ++ ": " ++ show succeeded ++ " succeeded, "
      ++ show problems ++ (if problems == 1 then " problem" else " problems")
      ++ concat [", " ++ show n ++ " " ++ label | (n,label) <- [(incomplete,"capture incomplete"),(shortened,"truncated")], n > 0]
      ++ (if sum demands > streamLimit then ", Journal output shortened" else "")
      ++ "."

-- Logical payload sizes, independent of how output is escaped for display.
sizes :: History -> [(Int, [Int])]
sizes (History _ history) = map measure history
  where
    measure (Invocation _ (Command bytes _) targets) = (B.length bytes, concatMap usage targets)
    usage (Target _ _ (ExitedWith _ a b) _) = [size a,size b]
    usage _ = [0,0]
    size (Channel _ _ _ parts) = sum (map pieceSize parts)

render :: Int -> Charset -> (FilePath -> String) -> History -> [String]
render width charset name (History total history) =
  plain ([ "No Manual commands yet." | null history ]
  ++ ["Last 3 invocations. 4 KiB command, 4 MiB output per invocation, 15,360 bytes per stream.",
      "Commands, output and scrollback can contain sensitive data. History ends on exit."]
  ++ [show (total - invocationLimit) ++ " older " ++ (if total == invocationLimit + 1 then "invocation" else "invocations") ++ " evicted." | total > invocationLimit])
  ++ concatMap invocation history
  where
    plain = concatMap (wrap width)
    invocation (Invocation n (Command bytes clipped) targets) =
      plain (["Manual #" ++ show n ++ " | " ++ show (length targets) ++ (if length targets == 1 then " repository" else " repositories"),
       "Command: " ++ showName charset bytes]
      ++ ["Command shortened for display (4 KiB)." | clipped]) ++ concatMap target targets
    target (Target path duration result problem) =
      plain ([name path, "  " ++ showName charset (pathBytes path),
       "  " ++ status result ++ maybe "" (\ns -> " | " ++ show (ns `div` 1000000) ++ " ms") duration]
      ++ ["  RepoConductor " ++ safe charset why | Just why <- [problem]])
      ++ case result of
        NoExit _ -> []
        ExitedWith _ out err -> channel "stdout" out ++ channel "stderr" err
    status (NoExit why) = safe charset why
    status (ExitedWith ExitSuccess _ _) = "Exited successfully (status 0)"
    status (ExitedWith (ExitFailure code) _ _)
      | code < 0 = "Terminated by signal " ++ show (negate code)
      | otherwise = "Exited with status " ++ show code
    channel label (Channel ending truncated omitted parts) =
      concatMap display parts
      ++ concat [note "output omitted by Journal limit" | omitted]
      ++ concat [note "output truncated" | truncated]
      ++ case ending of
        PipeStillOpen -> note "capture incomplete: pipe still open after exit"
        ReadFailed why -> note ("capture incomplete: " ++ safe charset why)
        Complete -> if null parts && not omitted then note "(empty)" else []
      where
        -- Each physical line identifies its source, even across a page
        -- boundary. A continuation has '+' in place of the separator space.
        mark symbol text =
          let prefix = if width >= 13 then "  " ++ label ++ " " ++ symbol
                       else (if label == "stdout" then "o" else "e") ++ symbol
              line separator chunk = prefix ++ separator ++ chunk
          in zipWith line (" " : repeat "+") (wrap (width - length prefix - 1) text)
        note = mark "!"
        payload = concatMap (mark "|") . showText charset
        display (Portion bytes) = payload bytes
        display Gap = note "output omitted between retained portions"
        display (Sample offset gap bytes) =
          note ("sample at byte " ++ show offset ++ " (may overlap retained portions)")
          ++ sampled ++ note "end of sample"
          where
            sampled
              | gap = let (front,back) = splitSample bytes
                      in payload front ++ note "[line middle omitted]" ++ payload back
              | otherwise = payload bytes
