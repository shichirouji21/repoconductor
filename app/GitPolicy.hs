{-# LANGUAGE OverloadedStrings #-}

-- | Terminal and trace policy is in effect even for the first inventory
-- query. Only an action needs to decide whether the user's transport can
-- run with this policy. Status stays local regardless of that decision.
module GitPolicy (Environment, protected, acting, settingPattern, policy, judge, concerns, advice) where

import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isDigit, isSpace, toLower)
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Publish.Model (Address, Trouble)
import Publish.Parse (parseConfigRecords)

type Environment = [(String,String)]

replace :: Environment -> Environment -> Environment
replace supplied rest = supplied ++ filter ((`notElem` map fst supplied) . fst) rest

-- Whether this variable can name a place that a trace goes to. The ones that
-- only shape a trace are listed. Whatever else Git adds counts as a target.
trace :: String -> Bool
trace name = ("GIT_TRACE" `isPrefixOf` name && name `notElem` shaping) || name == "GIT_CURL_VERBOSE"
  where
    shaping = ["GIT_TRACE_REDACT","GIT_TRACE_CURL_NO_DATA","GIT_TRACE_CURL_COMPONENTS"] ++ map ("GIT_TRACE2_" ++)
      ["BRIEF","EVENT_BRIEF","PERF_BRIEF","EVENT_NESTING","MAX_FILES","CONFIG_PARAMS","ENV_VARS","DST_DEBUG","REDACT","PARENT_SID","PARENT_NAME"]

-- A session of its own does not keep a program from opening the dashboard's
-- terminal if it is told the name. Signing programs look for it in GPG_TTY.
-- Git's own variables stay, because one that is missing can change the others.
namesTerminal :: (String,String) -> Bool
namesTerminal (name,value) = name `elem` ["GPG_TTY","SSH_TTY","TTY"] ||
  not ("GIT_" `isPrefixOf` name) && any (maybe False numbered . (`stripPrefix` value)) ["/dev/pts/","/dev/ttys","/dev/tty"]
  where numbered rest = not (null rest) && all isDigit rest

protected :: Environment -> Environment
protected = replace [("GIT_TERMINAL_PROMPT","0"),("GIT_ASKPASS",""),("SSH_ASKPASS",""),
                     ("SSH_ASKPASS_REQUIRE","never"),("GCM_INTERACTIVE","never"),
                     ("GIT_TRACE2","0"),("GIT_TRACE2_EVENT","0"),("GIT_TRACE2_PERF","0")]
            . filter (\variable -> not (trace (fst variable) || namesTerminal variable))

-- Preserve the existing command settings and keep automatic foreground
-- maintenance inside the job. A receiver owns its own configuration.
acting :: Maybe String -> Environment -> Environment
acting defaultSSH variables = replace overrides variables
  where
    existing = maybe "" (++ " ") (lookup "GIT_CONFIG_PARAMETERS" variables)
    overrides = ("GIT_CONFIG_PARAMETERS",existing ++ "'maintenance.autoDetach=false' 'gc.autoDetach=false'") :
      [("GIT_SSH_COMMAND",word ++ " -oBatchMode=yes") | Just word <- [defaultSSH]]

settingPattern :: B.ByteString
settingPattern = "^(core\\.(askpass|sshcommand)|ssh\\.variant|credential\\.interactive|trace2\\.(eventtarget|normaltarget|perftarget)|remote\\..*\\.(url|pushurl)|url\\..*\\.(insteadof|pushinsteadof))$"

advice :: Trouble
advice = "Git runs without prompts. For authentication, use a credential helper or SSH agent, or run Git outside RepoConductor."

-- A config query must not use a partial or foreign record to infer absence.
-- Keep remote URLs for masking, never as error messages.
policy :: Environment -> Maybe B.ByteString -> Either Trouble (Bool, [Address])
policy inherited raw = do
  settings <- maybe (Right []) parseConfigRecords raw
  when (raw /= Nothing && null settings || any (not . concerns . fst) settings)
    (Left "Git returned invalid transport settings")
  judge inherited settings

-- | The same for settings that have been read already, with none that does not
-- concern a transport.
judge :: Environment -> [(B.ByteString, Maybe B.ByteString)] -> Either Trouble (Bool, [Address])
judge inherited settings = do
  let value key = lookup key (reverse settings) >>= id
      config key = C.unpack <$> value key
      env key = lookup key inherited
      conflict label = Left (label <> " requests interactive input. " <> advice)
      disabled text = lower text `elem` ["","0","false","no","off","never"]
      asks key = maybe False (not . disabled) (env key)
      askpass = maybe (maybe False (not . null) (config "core.askpass")) (not . null) (env "GIT_ASKPASS")
      -- An empty variable leaves the setting in force. Any other value replaces it.
      traceEnabled (key,name) = maybe True null (env name) && maybe False (not . disabled) (config key)
      command = case env "GIT_SSH_COMMAND" of
        Just explicit -> Just explicit
        Nothing -> config "core.sshcommand"
      variant = maybe (config "ssh.variant") Just (env "GIT_SSH_VARIANT")
      defaultSSH = command == Nothing && env "GIT_SSH" == Nothing &&
                   maybe True ((`elem` ["auto","ssh"]) . lower) variant
  when (any ((== Nothing) . snd) settings)
    (Left "Git returned invalid transport settings")
  when (any (\(name,v) -> trace name && not (disabled v)) inherited || any traceEnabled targets)
    (Left "Git tracing may expose credentials. Turn tracing off or run Git outside RepoConductor.")
  when (asks "GIT_TERMINAL_PROMPT") (conflict "GIT_TERMINAL_PROMPT")
  when askpass (conflict "Git askpass")
  -- SSH_ASKPASS alone names a program that is there, as some logins do for
  -- every session. 'protected' keeps it from being used.
  when (asks "SSH_ASKPASS_REQUIRE") (conflict "SSH askpass")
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

targets :: [(B.ByteString, String)]
targets = [("trace2.eventtarget","GIT_TRACE2_EVENT"),("trace2.normaltarget","GIT_TRACE2"),("trace2.perftarget","GIT_TRACE2_PERF")]

remote, rewrite, concerns :: B.ByteString -> Bool
remote k = "remote." `B.isPrefixOf` k && any (`B.isSuffixOf` k) [".url",".pushurl"]
rewrite k = "url." `B.isPrefixOf` k && any (`B.isSuffixOf` k) [".insteadof",".pushinsteadof"]
-- | Whether this is one of the settings that 'settingPattern' asks for.
concerns k = k `elem` map fst targets || remote k || rewrite k ||
  k `elem` ["core.askpass","core.sshcommand","credential.interactive","ssh.variant"]

-- Leave compatible commands (including custom wrappers and agent use) intact.
-- Session and descriptor isolation do not depend on recognizing a command.
requestsPrompt :: String -> Bool
requestsPrompt text = any (`elem` ["-t","-tt"]) (words text) ||
  any (`isInfixOf` compact) ["batchmode=no","batchmodeno","batchmode=false","batchmodefalse","requesttty=force","requesttty=yes",
                            "ssh_askpass_require=force","git_terminal_prompt=1"]
  where compact = map toLower (filter (\c -> not (isSpace c || c `elem` ("'\"" :: String))) text)
