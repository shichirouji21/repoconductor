{-# LANGUAGE OverloadedStrings #-}

module PolicyTests (policyTests) where

import Control.Monad (forM_)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Either (isLeft)
import GitPolicy
import Test.Tasty
import Test.Tasty.HUnit

-- Synthetic settings are passed to pure policy code only. In particular
-- none of the trace destinations is ever enabled on a test process.
policyTests :: TestTree
policyTests = testGroup "Git input policy"
  [ testCase "trace requests are suppressed before inventory and reported without values" $ do
      forM_ ["GIT_TRACE","GIT_TRACE_PACKET","GIT_TRACE_CURL","GIT_CURL_VERBOSE","GIT_TRACE2_EVENT"] $ \key -> do
        let vars = [(key,"private-setting")]
        assertBool "active trace survived" (lookup key (protected vars) /= Just "private-setting")
        refuses (policy vars Nothing)
      refuses (policy [] (Just "trace2.eventtarget\nprivate-setting\0"))
      policy [("GIT_TRACE2_EVENT","0")] (Just "trace2.eventtarget\nprivate-setting\0") @?= Right (True,[])
  , testCase "only a trace target is a trace, and an unknown variable of that family counts as one" $ do
      let shaping = ["GIT_TRACE_REDACT","GIT_TRACE_CURL_NO_DATA","GIT_TRACE_CURL_COMPONENTS"] ++ map ("GIT_TRACE2_" ++)
            ["BRIEF","EVENT_BRIEF","PERF_BRIEF","EVENT_NESTING","MAX_FILES","CONFIG_PARAMS","ENV_VARS","DST_DEBUG","REDACT","PARENT_SID","PARENT_NAME"]
          target = Just "trace2.eventtarget\nprivate-setting\0"
      forM_ shaping $ \name -> do
        policy [(name,"1")] Nothing @?= Right (True,[])
        refuses (policy [(name,"1"),("GIT_TRACE2_PERF","private-setting")] Nothing)
        refuses (policy [(name,"1")] target)
      forM_ ["GIT_TRACE","GIT_TRACE2","GIT_TRACE2_EVENT","GIT_TRACE2_PERF","GIT_TRACE_SETUP","GIT_TRACE_PACKFILE","GIT_TRACE_BARE"
            ,"GIT_TRACE_NEW","GIT_TRACE2_NEW","GIT_TRACE2_BRIEFLY"] $ \name -> do
        refuses (policy [(name,"private-setting")] Nothing)
        lookup name (protected [(name,"private-setting")]) `elem` [Nothing,Just "0"] @?= True
      -- As in Git: an empty variable leaves the setting in force, any other value takes its place.
      refuses (policy [("GIT_TRACE2_EVENT","")] target)
      policy [("GIT_TRACE2_EVENT","off")] target @?= Right (True,[])
  , testCase "the name of a terminal is taken out, and nothing else that looks like it" $ do
      let kept = [("GNUPGHOME","/home/keys"),("TERM","xterm"),("SERIAL","/dev/ttyUSB0"),("MODEM","/dev/tty.usbserial-1"),("ANY","/dev/tty")
                 ,("NOTE","see /dev/pts/3"),("GIT_CONFIG_VALUE_0","/dev/pts/3"),("SSH_AUTH_SOCK","/tmp/agent")]
          named = [(name,value) | name <- ["GPG_TTY","SSH_TTY","TTY"], value <- ["/dev/ttys001","not a tty",""]] ++
                  [("OTHER",value) | value <- ["/dev/ttys001","/dev/pts/3","/dev/tty2"]]
      forM_ named $ \variable@(name,_) -> lookup name (protected (variable : kept)) @?= Nothing
      forM_ kept $ \(name,value) -> lookup name (protected (named ++ kept)) @?= Just value
  , testCase "explicit disabling and the effective command take precedence" $ do
      let configured = Just "core.askpass\nprivate-setting\0core.sshcommand\nssh -t\0"
          vars = [("GIT_ASKPASS",""),("GIT_SSH_COMMAND","ssh -i private-setting -oBatchMode=yes")]
      policy vars configured @?= Right (False,[])
      lookup "GIT_SSH_COMMAND" (acting Nothing (protected vars)) @?= lookup "GIT_SSH_COMMAND" vars
      policy [("GIT_SSH","private-setting")] Nothing @?= Right (False,[])
      policy [] (Just "ssh.variant\nsimple\0") @?= Right (False,[])
      policy [] (Just "core.sshcommand\nssh -i private-setting\0") @?= Right (False,[])
      policy [] (Just "core.askpass\nprivate-setting\0core.askpass\n\0") @?= Right (True,[])
      lookup "GIT_SSH_COMMAND" (acting (Just "ssh") []) @?= Just "ssh -oBatchMode=yes"
      forM_ [[],[("SSH_ASKPASS_REQUIRE","never")]] $ \require ->
        policy (("SSH_ASKPASS","private-setting") : require) Nothing @?= Right (True,[])
      forM_ ["force","prefer","PREFER","unknown"] $ \require ->
        refuses (policy [("SSH_ASKPASS_REQUIRE",require)] Nothing)
      forM_ ["0","off","false","NO"] $ \off -> policy [("GIT_TERMINAL_PROMPT",off)] Nothing @?= Right (True,[])
  , testCase "incompatible overrides and unframed settings are not silently accepted" $ do
      forM_ ["-tt","-o BatchMode=no","-o 'BatchMode no'","-oRequestTTY=force"] $ \option ->
        refuses (policy [("GIT_SSH_COMMAND","private-setting " ++ option)] Nothing)
      forM_ ["", "broken", "core.askpass\0", "credential.interactive\0", "unexpected\nvalue\0",
             "remote.origin.pushurl\nfirst\nsecond\0", "url.X.insteadof\nline\nbreak\0", "\xff\nvalue\0"] $ \bad ->
        refuses (policy [] (Just bad))
      forM_ ["1","on","true","yes","-1",replicate 10000 '1',"NaN","Infinity","-Infinity"] $ \bad ->
        refuses (policy [("GIT_TERMINAL_PROMPT",bad)] Nothing)
  , testCase "safe inventory keeps credential helpers, file protocol restrictions and agent routing" $ do
      let keys = [("SSH_AUTH_SOCK","agent"),("GIT_ALLOW_PROTOCOL","file"),("GIT_CONFIG_COUNT","1"),
                  ("GIT_CONFIG_KEY_0","credential.helper"),("GIT_CONFIG_VALUE_0","helper")]
          final = acting (Just "ssh") (protected keys)
      forM_ keys $ \(k,v) -> lookup k final @?= Just v
      forM_ [("GIT_ASKPASS",""),("SSH_ASKPASS",""),("GIT_TERMINAL_PROMPT","0"),("SSH_ASKPASS_REQUIRE","never")] $
        \(k,v) -> lookup k final @?= Just v
      let raw = "remote.origin.url\nfile:///tmp/one\0remote.origin.pushurl\nfile:///tmp/two\0"
      policy [] (Just raw) @?= Right (True,["file:///tmp/one","file:///tmp/two"])
  ]
  where
    refuses result = do
      assertBool "expected refusal" (isLeft result)
      assertBool "configuration value reached diagnostics" (not ("private-setting" `B.isInfixOf` either id (const C.empty) result))
