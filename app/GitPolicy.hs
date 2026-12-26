{-# LANGUAGE OverloadedStrings #-}

-- | Terminal and trace policy is in effect even for the first inventory
-- query. Only an action needs to decide whether the user's transport can
-- run with this policy. Status stays local regardless of that decision.
module GitPolicy (Environment, protected, acting, settingPattern, policy, advice) where

import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isSpace, toLower)
import Data.List (isInfixOf, isPrefixOf)
import Publish.Model (Address, Trouble)
import Publish.Parse (parseConfigRecords)

type Environment = [(String,String)]

replace :: Environment -> Environment -> Environment
replace supplied rest = supplied ++ filter ((`notElem` map fst supplied) . fst) rest

trace :: String -> Bool
trace name = ("GIT_TRACE" `isPrefixOf` name && name `notElem` harmless) || name == "GIT_CURL_VERBOSE"
  where harmless = ["GIT_TRACE_REDACT","GIT_TRACE_CURL_NO_DATA","GIT_TRACE2_PARENT_SID","GIT_TRACE2_PARENT_NAME"]

protected :: Environment -> Environment
protected = replace [("GIT_TERMINAL_PROMPT","0"),("GIT_ASKPASS",""),("SSH_ASKPASS",""),
                     ("SSH_ASKPASS_REQUIRE","never"),("GCM_INTERACTIVE","never"),
                     ("GIT_TRACE2","0"),("GIT_TRACE2_EVENT","0"),("GIT_TRACE2_PERF","0")]
            . filter (not . trace . fst)

-- Preserve the existing command settings and keep automatic foreground
-- maintenance inside the job. A receiver owns its own configuration.
acting :: Bool -> Environment -> Environment
acting defaultSSH variables = replace overrides variables
  where
    existing = maybe "" (++ " ") (lookup "GIT_CONFIG_PARAMETERS" variables)
    overrides = ("GIT_CONFIG_PARAMETERS",existing ++ "'maintenance.autoDetach=false' 'gc.autoDetach=false'") :
      [("GIT_SSH_COMMAND","ssh -oBatchMode=yes") | defaultSSH]

settingPattern :: B.ByteString
settingPattern = "^(core\\.(askpass|sshcommand)|ssh\\.variant|credential\\.interactive|trace2\\.(eventtarget|normaltarget|perftarget)|remote\\..*\\.(url|pushurl)|url\\..*\\.(insteadof|pushinsteadof))$"

advice :: Trouble
advice = "Git runs without prompts. For authentication, use a credential helper or SSH agent, or run Git outside RepoConductor."

-- A config query must not use a partial or foreign record to infer absence.
-- Keep remote URLs for masking, never as error messages.
policy :: Environment -> Maybe B.ByteString -> Either Trouble (Bool, [Address])
policy inherited raw = do
  settings <- maybe (Right []) parseConfigRecords raw
  let value key = lookup key (reverse settings) >>= id
      config key = C.unpack <$> value key
      env key = lookup key inherited
      present key = maybe False (not . null) (env key)
      conflict label = Left (label <> " requests interactive input. " <> advice)
      disabled text = lower text `elem` ["","0","false","no","off","never"]
      asks key = maybe False (not . disabled) (env key)
      askpass = maybe (maybe False (not . null) (config "core.askpass")) (not . null) (env "GIT_ASKPASS")
      traceEnabled (key,name) = env name == Nothing && maybe False (not . disabled) (config key)
      command = case env "GIT_SSH_COMMAND" of
        Just explicit -> Just explicit
        Nothing -> config "core.sshcommand"
      variant = maybe (config "ssh.variant") Just (env "GIT_SSH_VARIANT")
      defaultSSH = command == Nothing && env "GIT_SSH" == Nothing &&
                   maybe True ((`elem` ["auto","ssh"]) . lower) variant
  when (raw /= Nothing && null settings || any (\(k,v) -> not (valid k) || v == Nothing) settings)
    (Left "Git returned invalid transport settings")
  when (any (\(name,v) -> trace name && not (disabled v)) inherited || any traceEnabled targets)
    (Left "Git tracing may expose credentials. Turn tracing off or run Git outside RepoConductor.")
  when (asks "GIT_TERMINAL_PROMPT") (conflict "GIT_TERMINAL_PROMPT")
  when askpass (conflict "Git askpass")
  when (asks "SSH_ASKPASS_REQUIRE" ||
        (present "SSH_ASKPASS" && fmap lower (env "SSH_ASKPASS_REQUIRE") /= Just "never"))
    (conflict "SSH askpass")
  when (asks "GCM_INTERACTIVE" || maybe False (not . disabled) (config "credential.interactive"))
    (conflict "The credential helper configuration")
  when (maybe False requestsPrompt command) (conflict "The SSH command")
  let addresses = [v | (k,Just v) <- settings, remote k]
      rewrites = [k | (k,_) <- settings, rewrite k]
  unless (all (not . B.elem 10) (addresses ++ rewrites ++ [v | (k,Just v) <- settings, rewrite k]))
    (Left "Cannot distinguish multiline Git destinations")
  return (defaultSSH, addresses)
  where
    lower = map toLower
    targets = [("trace2.eventtarget","GIT_TRACE2_EVENT"),("trace2.normaltarget","GIT_TRACE2"),("trace2.perftarget","GIT_TRACE2_PERF")]
    target k = k `elem` map fst targets
    remote k = "remote." `B.isPrefixOf` k && any (`B.isSuffixOf` k) [".url",".pushurl"]
    rewrite k = "url." `B.isPrefixOf` k && any (`B.isSuffixOf` k) [".insteadof",".pushinsteadof"]
    valid k = target k || remote k || rewrite k ||
      k `elem` ["core.askpass","core.sshcommand","credential.interactive","ssh.variant"]

-- Leave compatible commands (including custom wrappers and agent use) intact.
-- Session and descriptor isolation do not depend on recognizing a command.
requestsPrompt :: String -> Bool
requestsPrompt text = any (`elem` ["-t","-tt"]) (words text) ||
  any (`isInfixOf` compact) ["batchmode=no","batchmodeno","batchmode=false","batchmodefalse","requesttty=force","requesttty=yes",
                            "ssh_askpass_require=force","git_terminal_prompt=1"]
  where compact = map toLower (filter (\c -> not (isSpace c || c `elem` ("'\"" :: String))) text)
