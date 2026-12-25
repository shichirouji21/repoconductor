{-# LANGUAGE OverloadedStrings #-}

module TagFormatTests (tagFormatTests) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.Text.Encoding as T
import Tags.Format
import Test.Tasty
import Test.Tasty.HUnit

tagFormatTests :: TestTree
tagFormatTests = testGroup "tag format"
  [ testCase "empty old store and empty versioned store differ" $ do
      decodeStore "" @?= Right (Store True [])
      encodeStore [] @?= Right (header <> "End 0\n")
      decodeStore (header <> "End 0\n") @?= Right (Store False [])
    -- Generated with formatLine and T.unlines from v0.2.0 and v1.0.0.
    -- In the slash format the final CR is data, and the empty fields disappear.
  , testCase "slash writer, delimiters, repeats, escapes and CR" $
      old (T.encodeUtf8 "a/red/red/á//a|b/a/b/\r\nempty/\nrepo/\ESC//x\\y/end\n")
        [ Pending Slash "a" ["red","red","á","a|b","a","b","\r"]
        , Pending Slash "empty" []
        , Pending Slash "repo" ["\ESC","x\\y","end"] ]
  , testCase "tuple writer, leftover basenames and placeholder" $
      old ("(\"a\",[\"red\",\"red\",\"\\225\",\"\",\"a|b\",\"a/b\",\"\\r\"])\n" <>
           "(\"empty\",[])\n(\"(\\\"cut\",[\"k\"])\n(\"repo\",[\"\\ESC\",\"\",\"x\\\\y\",\"end\"])\n" <>
           "(\"/old/../alias/a\",[])\n")
        [ Pending Tuple "a" ["red","red","á","","a|b","a/b","\r"]
        , Pending Tuple "empty" [], Pending Tuple "(\"cut" ["k"]
        , Pending Tuple "repo" ["\ESC","","x\\y","end"], Pending Tuple "/old/../alias/a" [] ]
  , testCase "tuple wins over slash and mixed formats retain source order" $
      old ("(\"/r\",[\"x\"])\n(team)/red\n ( \"/alias\" , [ \"\" ] )\r\n")
        [Pending Tuple "/r" ["x"], Pending Slash "(team)" ["red"], Pending Tuple "/alias" [""]]
  , testCase "punctuation in ordinary names and slash fields" $
      old "[team]/[(\"/x\",[])]\n{team}/tag\n(ops) 2/\"quote\"\n"
        [Pending Slash "[team]" ["[(\"","x\",[])]"], Pending Slash "{team}" ["tag"], Pending Slash "(ops) 2" ["\"quote\""]]
  , testCase "different historical spellings of the same bytes survive" $
      old "(\"/\\225\",[\"first\"])\n(\"/\\56515\\56481\",[\"second\"])\n"
        [Pending Tuple "/á" ["first"], Pending Tuple "/\xdcC3\xdcA1" ["second"]]
  , testCase "cut and ambiguous structured data never fall back to slash" $
      forM_ ["(\"cut/k", "(\"/r\",[\"x\"", "   (\"/r\",", "(/r\",[\"a\"])", "\"/r\",[\"a\"])",
             "(\"/r\",[\"a\"])junk", "(\"/r\",True)", "(\"/r\",[1])", "(\"x/y\",[\"red\"])",
             "RepoConductor tags 2/foo", "Pending Tuple \"/r\" []", "Bound \"/r\" (Stamp 1 2 3 4) []"] $ \line ->
        bad ("outside/keep\n" <> line <> "\n")
  , testCase "unsupported structured representations are not slash entries" $
      forM_ ["[(\"/r\",[])]", "[ \"/r\", [] ]", " {\"key\":\"/r\", \"tags\": []}",
             "\xef\xbb\xbf(\"/r\",[", "Bound\t\"/r\" (Stamp 1 2 3 4) []"] $ \line -> bad (line <> "\n")
  , testCase "framing, keys and UTF-8 checked across the entire store" $
      forM_ ["bare\n", "\n", "r/t\n\n", "a/b", "(\"/x\",[])", "/red\n", "(\"\",[])\n",
             "a\NULb/red\n", "(\"/a\\NULb\",[])\n", "(\"/\\55296\",[])\n", "(\"a\",[\"\\57343\"])\n",
             "r/\xff\n", "r/\xc3\n", "r/\xed\xa0\x80\n"] $ \bytes -> bad ("outside/keep\n" <> bytes)
  , testCase "exact duplicate keys are invalid even with identical labels" $ do
      forM_ ["a/one\na/one\n", "a/one\n(\"a\",[\"two\"])\n", "(\"/r\",[])\n(\"/r\",[])\n",
             "(\"a\",[])\n(\"\\97\",[])\n", header <> bound <> bound <> "End 2\n",
             header <> bound <> "Pending Tuple \"/r\" [\"a|b\"]\nEnd 2\n"] bad
      refused (encodeStore [Pending Slash "a" [], Pending Tuple "a" []])
  , testCase "canonical ASCII encoding with provenance and ordered labels" $ do
      let rs = [ Pending Slash "a" ["red"], Pending Tuple "/other" [""]
               , Bound "/r" (Stamp 1 2 3 4) ["a|b"] ]
      encodeStore rs @?= Right example
      decodeStore example @?= Right (Store False rs)
  , testCase "every nonempty truncated prefix and a missing complete row fail" $ do
      forM_ [1 .. B.length example - 1] (bad . flip B.take example)
      bad (header <> bound <> "End 2\n")
      bad (example <> "End 3\n")
      bad (example <> "bad/trailing\n")
  , testCase "unknown versions, wrong counts, types and representation" $ do
      bad ("RepoConductor tags 2\n" <> bound <> "End 1\n")
      forM_ ["", "-1", "01", "True", "NaN", "Infinity", "-Infinity", C.replicate 500 '9'] $ \count ->
        bad (header <> bound <> "End " <> count <> "\n")
      forM_ ["Pending Unknown \"repo\" []", "Pending Tuple \"a\" True", "Pending Tuple \"a\" [1]",
             "Pending Tuple \"a\" [] ", "Pending Tuple \"a\" [\"\xc3\xa1\"]", "old/red",
             "Bound \"/r\" (Stamp True 2 3 4) []", "Bound \"/r\" (Stamp 1 NaN 3 4) []",
             "Bound \"/r\" (Stamp 1 2 Infinity 4) []", "Bound \"/r\" (Stamp 1 2 3 (-Infinity)) []"] $ \line ->
        bad (header <> line <> "\nEnd 1\n")
  , testCase "check stamp ranges before narrowing" $ do
      let u = 18446744073709551615
          s = 9223372036854775807
      roundTrip [Bound "/x" (Stamp 0 1 1 0) [], Bound "/y" (Stamp u u s 999999999) []]
      forM_ [ Stamp (-1) 2 3 4, Stamp (u+1) 2 3 4, Stamp 1 0 3 4, Stamp 1 (u+1) 3 4
            , Stamp 1 2 0 4, Stamp 1 2 (s+1) 4, Stamp 1 2 3 (-1), Stamp 1 2 3 1000000000
            , Stamp (10 ^ (500 :: Int)) 2 3 4 ] $ \stamp -> invalid (Bound "/r" stamp [])
  , testCase "bound paths are canonical and pending sources keep their grammar" $ do
      forM_ ["r", "/a/..", "/a/.", "/a//b", "/a/", "/a\NULb", "/\xd800", "/\xdcC3\xdcA1"] $ \path ->
        invalid (Bound path (Stamp 1 2 3 4) [])
      forM_ [Pending Slash "/r" ["a"], Pending Slash "r" [""], Pending Slash "r" ["a/b"],
             Pending Slash "r" ["a\nb"], Pending Tuple "a/b" [], Pending Tuple "" []] invalid
  , testCase "round trips for control characters, UTF-8 and raw path bytes" $
      forM_ ["\NUL", "\"", "\\", "\n", "\ESC", "\xdc80", "\xdcff", "å1", "e\x301", "☃", "😀"] $ \label ->
        roundTrip [Bound "/r\xdcff" (Stamp 1 2 3 4) [label,"",label,"a","b","a|b"]]
  ]
  where
    header = "RepoConductor tags 1\n"
    bound = "Bound \"/r\" (Stamp 1 2 3 4) [\"a|b\"]\n"
    example = header <> "Pending Slash \"a\" [\"red\"]\nPending Tuple \"/other\" [\"\"]\n" <> bound <> "End 3\n"
    old bytes expected = do
      decodeStore bytes @?= Right (Store True expected)
      roundTrip expected
    roundTrip rs = (encodeStore rs >>= decodeStore) @?= Right (Store False rs)
    invalid record = do
      bad (header <> C.pack (show record) <> "\nEnd 1\n")
      refused (encodeStore [record])
    bad :: ByteString -> Assertion
    bad = refused . decodeStore
    refused result = case result of
      Left reason -> assertBool "missing error message" (not (null reason))
      Right accepted -> assertFailure ("unexpected acceptance of " ++ show accepted)
