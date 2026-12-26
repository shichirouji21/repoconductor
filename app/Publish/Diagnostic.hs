{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Redact before any head, tail or diagnostic-line sampling. A split read is
-- not the end of a word or the end of a known password.
module Publish.Diagnostic
  ( Redactor, redactor, redact
  , maskAddress, addressSecrets, maskAddressesIn, maskSecrets
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as L
import Data.Char (toLower)
import Data.List (minimumBy)
import Data.Ord (Down(..), comparing)
import qualified Data.Set as Set

-- | Git often prefixes an address (e.g. "url=https://..."). Locate the
-- authority before replacing even a single known byte. A password such as
-- "tt" can otherwise hide the scheme of a different URL from the parser.
-- Keep the destination and non-HTTP login. Omit query and fragment payloads.
maskAddress :: ByteString -> ByteString
maskAddress = fst . addressParts

addressParts :: ByteString -> (ByteString, [ByteString])
addressParts token
  | B.null rest = (token, [])
  | "://" `B.isInfixOf` location = ("[ambiguous-address]", secrets)
  | otherwise = (prefix <> shown <> suffix, secrets)
  where
    (scheme, rest) = B.breakSubstring "://" token
    prefix = scheme <> "://"
    (beforeFragment, fragment) = C.break (== '#') (B.drop 3 rest)
    (location, query) = C.break (== '?') beforeFragment
    suffix = hide "?***" query <> hide "#***" fragment
    hide marker bytes = if B.null bytes then "" else marker
    authority = C.takeWhile (/= '/') location
    http = any (`B.isSuffixOf` C.map toLower scheme) ["http", "https"]
    (shown, credentials) = case C.elemIndexEnd '@' authority of
      Nothing -> (location, [])
      Just at ->
        let user = B.take at authority
            host = B.drop at location
            (name, password) = C.break (== ':') user
        in if http then ("***" <> host, [user, name, B.drop 1 password])
           else if B.null password then (location, [])
           else (name <> ":***" <> host, [B.drop 1 password])
    secrets = credentials ++ values query ++ values fragment
    values field =
      let payload = B.drop 1 field
          value pair = case C.break (== '=') pair of
            (_, setting) | not (B.null setting) -> B.drop 1 setting
            _ -> pair
      in payload : map value (C.splitWith (\c -> c == '&' || c == ';') payload)

-- | A later error can quote a value on its own, possibly decoded.
addressSecrets :: [ByteString] -> [ByteString]
addressSecrets addresses = Set.toList . Set.delete B.empty . Set.fromList $
  [variant | address <- addresses, secret <- snd (addressParts address), variant <- [secret, decoded secret]]
  where
    decoded = B.unfoldr $ \bytes -> case B.uncons bytes of
      Just (37, more)
        | Just (x, rest) <- B.uncons more, Just (y, tailBytes) <- B.uncons rest
        , Just hi <- hex x, Just lo <- hex y -> Just (hi * 16 + lo, tailBytes)
      other -> other
    hex byte
      | byte >= 48 && byte <= 57 = Just (byte - 48)
      | byte >= 65 && byte <= 70 = Just (byte - 55)
      | byte >= 97 && byte <= 102 = Just (byte - 87)
      | otherwise = Nothing

-- | Complete diagnostic text and pipe readers use the same projection.
maskAddressesIn :: ByteString -> ByteString
maskAddressesIn = maskSecrets []

maskSecrets :: [ByteString] -> ByteString -> ByteString
maskSecrets addresses text = let (shown, _, _) = redact True text (redactor addresses) in shown

data Redactor = Redactor [ByteString] !Int !ByteString !WordPart !Context

data WordPart = Short !ByteString | TooLong !Context

-- Git can include a malformed helper reply in an "invalid credential
-- line:" warning. A reply is private through the next line ending.
data Context = Plain | Invalid | Credential | Private

redactor :: [ByteString] -> Redactor
redactor addresses = Redactor secrets overlap B.empty (Short B.empty) Plain
  where
    secrets = addressSecrets addresses
    overlap = maximum (0 : map ((subtract 1) . B.length) secrets)

-- | Incomplete input leaves the last potentially sensitive fragment pending.
-- Once a token is too large to classify within the bound, omit the whole token.
redact :: Bool -> ByteString -> Redactor -> (ByteString, Redactor, Bool)
redact eof chunk (Redactor secrets overlap pending word context) =
  (shown, Redactor secrets overlap more remaining nextContext, omitted)
  where
    (rendered, remaining, nextContext, skipped) = maskWords eof word context chunk
    (shown, more) = maskKnown secrets (if eof then 0 else overlap) (pending <> rendered)
    omitted = skipped || case remaining of TooLong _ -> True; Short _ -> False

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

maskWords :: Bool -> WordPart -> Context -> ByteString -> (ByteString, WordPart, Context, Bool)
maskWords eof = go mempty False
  where
    done out word context skipped = (L.toStrict (Builder.toLazyByteString out), word, context, skipped)
    empty = Short B.empty
    go out !skipped _ Private bytes =
      case C.dropWhile (not . lineEnd) bytes of
        rest | B.null rest -> done out empty Private skipped
             | otherwise -> go out skipped empty Plain rest
    go out !skipped word context bytes =
      let (fragment, rest) = C.break separator bytes
          part = extend context word fragment
          (shown, after) = project context part
          emitted = out <> Builder.byteString shown
          omitted = case part of TooLong _ -> True; Short _ -> skipped
      in if B.null rest
         then if eof then done emitted empty Plain omitted else done out part context omitted
         else case after of
           Private -> go emitted omitted empty Private rest
           _ -> let (space, next) = C.span separator rest
                in go (emitted <> Builder.byteString space) omitted empty
                     (if C.any lineEnd space then Plain else after) next
    -- Apostrophes and parentheses can occur inside user information.
    -- Char8.isSpace would also split arbitrary text at byte 0xa0.
    separator char = char == ' ' || (char >= '\t' && char <= '\r')
    lineEnd char = char == '\n' || char == '\r'
    extend _ word@(TooLong _) _ = word
    extend context (Short prefix) fragment
      -- Even when the token is omitted, a helper reply may contain spaces.
      | B.length fragment > room = TooLong (snd (project context (Short (prefix <> B.take room fragment))))
      | otherwise = Short (B.copy (prefix <> fragment))
      where room = 4096 - B.length prefix

project :: Context -> WordPart -> (ByteString, Context)
project _ (TooLong after) = ("[overlong diagnostic token omitted]", after)
project context (Short word)
  | B.null word = ("", context)
  | Invalid <- context, lower == "credential" = (word, Credential)
  | Credential <- context, "line:" `B.isPrefixOf` lower = ("line: ***", Private)
  | lower == "invalid" = (word, Invalid)
  | field : _ <- filter (`B.isPrefixOf` lower) privateFields = (field <> "***", Private)
  | otherwise = (maskAddress word, Plain)
  where
    lower = C.map toLower word
    privateFields = ["password=", "username=", "oauth_refresh_token=", "credential=", "state[]="]
