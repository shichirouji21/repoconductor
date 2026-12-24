{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Redact before any head, tail or diagnostic-line sampling. A split read is
-- not the end of a word or the end of a known password.
module Publish.Diagnostic (Redactor, redactor, redact) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as L
import Data.Char (isSpace)
import Data.List (minimumBy)
import Data.Ord (Down(..), comparing)
import Publish.Text (addressSecrets, maskAddress)

data Redactor = Redactor [ByteString] !Int !ByteString !WordPart

data WordPart = Short !ByteString | TooLong

redactor :: [ByteString] -> Redactor
redactor addresses = Redactor secrets overlap B.empty (Short B.empty)
  where
    secrets = addressSecrets addresses
    overlap = maximum (0 : map ((subtract 1) . B.length) secrets)

-- | Incomplete input leaves the last potentially sensitive fragment pending.
-- Once a token is too large to classify within the bound, omit the whole token.
redact :: Bool -> ByteString -> Redactor -> (ByteString, Redactor, Bool)
redact eof chunk (Redactor secrets overlap pending word) =
  (L.toStrict (Builder.toLazyByteString (rendered <> lastWord)), Redactor secrets overlap more remaining, omitted)
  where
    (knownMasked, more) = maskKnown secrets (if eof then 0 else overlap) (pending <> chunk)
    (rendered, remaining, skipped) = maskWords word knownMasked
    lastWord = if eof then showWord remaining else mempty
    omitted = skipped || case remaining of TooLong -> True; Short _ -> False

maskKnown :: [ByteString] -> Int -> ByteString -> (ByteString, ByteString)
maskKnown [] _ bytes = (bytes, B.empty)
maskKnown secrets overlap bytes = go mempty bytes
  where
    go out rest =
      let available = max 0 (B.length rest - overlap)
          matches = [(B.length before, B.length key) | key <- secrets
                    , let (before, after) = B.breakSubstring key rest, not (B.null after)]
      in case matches of
           [] -> finish out available rest
           _  -> let (start, width) = minimumBy (comparing (\(a, b) -> (a, Down b))) matches
                 in if start < available
                    then go (out <> Builder.byteString (B.take start rest) <> "***") (B.drop (start + width) rest)
                    else finish out available rest
    finish out available rest =
      (L.toStrict (Builder.toLazyByteString (out <> Builder.byteString (B.take available rest))),
       B.copy (B.drop available rest))

maskWords :: WordPart -> ByteString -> (Builder.Builder, WordPart, Bool)
maskWords original = go mempty original False
  where
    go out word !skipped bytes =
      let (fragment, rest) = C.break separator bytes
          part = extend word fragment
      in if B.null rest then (out, part, skipped)
         else let (separators, next) = C.span separator rest
                  skippedWord = case part of TooLong -> True; Short _ -> False
              in go (out <> showWord part <> Builder.byteString separators) (Short B.empty)
                    (skipped || skippedWord) next
    separator char = isSpace char || char `elem` ("'\"<>()" :: String)
    extend TooLong _ = TooLong
    extend (Short prefix) fragment
      | B.length prefix + B.length fragment > 4096 = TooLong
      | otherwise = Short (B.copy (prefix <> fragment))

showWord :: WordPart -> Builder.Builder
showWord TooLong = "[overlong diagnostic token omitted]"
showWord (Short word) = Builder.byteString (maskAddress word)
