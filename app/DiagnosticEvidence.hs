-- | Recognize conventional diagnostic evidence without changing stored output.
module DiagnosticEvidence
  ( SamplePriority(..), samplePriority, specificGitCause, explicitDiagnostic
  , diagnosticCue, conventionalCue, standaloneConventional, toolDiagnosticContext, diagnosticFields, evidenceText
  ) where

import Data.Char (isAlphaNum, isHexDigit, isSpace, toLower)
import Data.List (isPrefixOf, tails)

data SamplePriority = ProgressSample | WarningSample | DiagnosticSample | GitSample | ConflictSample
  deriving (Eq, Ord)

samplePriority :: String -> Maybe SamplePriority
samplePriority output
  | Just priority <- gitPriority message = Just priority
  | diagnosticCue fields = Just DiagnosticSample
  | "warning:" `isPrefixOf` message = Just WarningSample
  | "!" `isPrefixOf` message = Just ProgressSample
  | otherwise = Nothing
  where
    text = evidenceText output
    message = map toLower text
    fields = case diagnosticFields text of
      Just (_, context, payload) -> (Just context, payload)
      Nothing -> (Nothing, text)

gitPriority :: String -> Maybe SamplePriority
gitPriority message
  | startsWords "conflict" = Just ConflictSample
  | message == "fatal: could not read from remote repository." = Nothing
  | startsWords "nothing to commit" || any (`isPrefixOf` message) gitPrefixes = Just GitSample
  | otherwise = Nothing
  where
    gitPrefixes = ["fatal:", "error:", "! [rejected]", "! [remote rejected]", "! [remote failure]"]
    startsWords prefix = prefix `isPrefixOf` message && case drop (length prefix) message of
      [] -> True
      next : _ -> not (isAlphaNum next || next == '_')

specificGitCause :: String -> Bool
specificGitCause = maybe False (>= GitSample) . gitPriority . map toLower . evidenceText

explicitDiagnostic :: String -> String -> Bool
explicitDiagnostic leading ending = case break (== ':') (evidenceText leading) of
  (level, ':' : space : message) ->
    isSpace space && map toLower level `elem` ["fatal", "error", "warning"]
      && (any (not . isSpace) message || any (not . isSpace) ending)
  _ -> False

-- Conventional diagnostics help select retained evidence and compact previews. These cues say
-- nothing about the exit result, and the original stream text stays ordered.
diagnosticCue :: (Maybe String, String) -> Bool
diagnosticCue (context, payload) =
  maybe False (severity . map toLower) context
  || any severityPrefix (message : map (dropWhile isSpace . drop 1) (filter startsField (tails message)))
  || conventionalCue output
  where
    output = evidenceText payload
    message = map toLower output
    severity word = word `elem` ["error", "fatal", "failed", "failure"]
    severityPrefix text = case break (== ':') text of
      (level, ':' : ' ' : _ : _) -> severity level
      _ -> False
    startsField (':' : ' ' : _) = True
    startsField _ = False

conventionalCue :: String -> Bool
conventionalCue text =
  any (\rest -> any (`isPrefixOf` rest) diagnosticPhrases) (tails (diagnosticTokens text))

standaloneConventional :: String -> Bool
standaloneConventional text = diagnosticTokens (evidenceText text) `elem` diagnosticPhrases

toolDiagnosticContext :: String -> Bool
toolDiagnosticContext text = case break (== ':') (evidenceText text) of
  (tool, ':' : space : _) -> isSpace space && any isAlphaNum tool && all toolCharacter tool
  _ -> False
  where toolCharacter char = isAlphaNum char || char `elem` ("./_+-" :: String)

diagnosticTokens :: String -> [String]
diagnosticTokens = words . map separate
  where
    separate char
      | isAlphaNum char = toLower char
      | otherwise = ' '

diagnosticPhrases :: [[String]]
diagnosticPhrases = map diagnosticTokens
  [ "permission denied", "operation not permitted", "access denied", "no such file or directory"
  , "not a directory", "is a directory", "directory not empty", "file exists", "file name too long"
  , "invalid argument", "operation not supported", "too many open files"
  , "read-only file system", "no space left on device", "device or resource busy"
  , "resource temporarily unavailable", "input/output error", "broken pipe", "command not found"
  , "connection refused", "connection reset", "connection timed out", "operation timed out"
  , "failed to", "unable to", "cannot open"
  ]

diagnosticFields :: String -> Maybe (String, String, String)
diagnosticFields text = case break (== ':') text of
  (program, ':' : ' ' : remaining) | not (null program) -> case break (== ':') remaining of
    (context, ':' : ' ' : message) | not (null context || null message) -> Just (program, context, message)
    _ -> Nothing
  _ -> Nothing

-- Ignore encoded control prefixes for ranking, never for retained output.
-- An escaped color or bad byte does not make the message after it opaque.
evidenceText :: String -> String
evidenceText text = case dropWhile isSpace text of
  '\ESC' : '[' : more -> skipControl more
  '\\' : 'x' : '1' : 'b' : '[' : more -> skipControl more
  '\\' : 'x' : a : b : more | isHexDigit a && isHexDigit b -> evidenceText more
  '\\' : 'u' : '{' : more | (digits, '}' : rest) <- span isHexDigit more, not (null digits) ->
    evidenceText rest
  '\\' : 't' : more -> evidenceText more
  remaining -> remaining
  where skipControl = evidenceText . drop 1 . dropWhile (\char -> char < '@' || char > '~')
