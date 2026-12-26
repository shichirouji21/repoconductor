{-# LANGUAGE OverloadedStrings #-}

-- | Text for the screen, made from bytes that nobody vouches for.
module Publish.Text
  (Charset(..), showName, showRepository, showText, maskAddress, maskSecrets, maskAddressesIn, addressSecrets, pathBytes, pathString) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (GeneralCategory(..), chr, generalCategory, isDigit, isPrint, ord)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Word (Word8)
import Numeric (showHex)
import Publish.Diagnostic (addressSecrets, maskAddress, maskAddressesIn, maskSecrets)

-- | What the terminal's encoding can show.
data Charset = Utf8 | AsciiOnly
  deriving (Eq, Show)

-- | A name in a form that is different for every different name. A name with anything unusual in it, a leading or
-- trailing space included, is quoted, and what cannot be seen or would act on the terminal is spelled out.
showName :: Charset -> ByteString -> String
showName charset name
  | plain     = map character parts
  | otherwise = "\"" ++ concatMap quoted parts ++ "\""
  where
    parts = decode name
    plain = not (null parts) && all isPlain parts && not (edge (head' parts)) && not (edge (last' parts))
    isPlain part = visible charset part && part `notElem` [Right '"', Right '\\']
    edge = (== Right ' ')
    head' = foldr const (Right ' ')
    last' = foldl (\_ part -> part) (Right ' ')
    character = either (const '?') id
    quoted (Right '"')  = "\\\""
    quoted (Right '\\') = "\\\\"
    quoted part         = spelled charset part

-- | Reserve the unquoted [#N] prefix for generated dashboard references.
-- Ordinary quoting has already escaped any literal quote or backslash.
showRepository :: Charset -> ByteString -> String
showRepository charset name = case displayed of
  '[' : '#' : more | (digits, ']' : _) <- span isDigit more, not (null digits) ->
    '"' : displayed ++ ['"']
  _ -> displayed
  where displayed = showName charset name

-- | Running text from Git, a hook or a remote. Lines stay lines; everything else that would act on the terminal is
-- spelled out.
showText :: Charset -> ByteString -> [String]
showText charset text = [concatMap (spelled charset) (decode (withoutReturn line)) | line <- C.lines text]
  where withoutReturn line = maybe line id (C.stripSuffix "\r" line)

spelled :: Charset -> Either Word8 Char -> String
spelled charset part
  | visible charset part = either (const "") (: []) part
spelled _ (Left byte)    = "\\x" ++ pad 2 (showHex byte "")
spelled _ (Right '\n')   = "\\n"
spelled _ (Right '\t')   = "\\t"
spelled _ (Right char)
  | ord char < 0x80      = "\\x" ++ pad 2 (showHex (ord char) "")
  | otherwise            = "\\u{" ++ showHex (ord char) "}"

pad :: Int -> String -> String
pad width digits = replicate (width - length digits) '0' ++ digits

visible :: Charset -> Either Word8 Char -> Bool
visible _ (Left _) = False
visible charset (Right char) =
  isPrint char && (charset == Utf8 || ord char < 0x80)
    && (char == ' ' || generalCategory char `notElem` [Space, Format, LineSeparator, ParagraphSeparator])

-- | UTF-8, with every byte that is not part of it kept apart.
decode :: ByteString -> [Either Word8 Char]
decode bytes
  | B.null bytes = []
  | otherwise =
      let (valid, _) = T.validateUtf8Chunk bytes
          (good, rest) = B.splitAt valid bytes
      in map Right (T.unpack (T.decodeUtf8Lenient good)) ++ case B.uncons rest of
           Nothing            -> []
           Just (byte, more)  -> Left byte : decode more

-- | A path of the file system as bytes. The system hands out names it cannot decode with each such byte in a
-- character of its own.
pathBytes :: FilePath -> ByteString
pathBytes = B.concat . map bytes
  where
    bytes char
      | ord char >= 0xdc80 && ord char <= 0xdcff = B.singleton (fromIntegral (ord char - 0xdc00))
      | otherwise                                = T.encodeUtf8 (T.singleton char)

-- | Preserve the bytes of a Git name for filtering, escaping them only when
-- it is rendered. The surrogate convention matches 'pathBytes'.
pathString :: ByteString -> String
pathString = map (either (chr . (0xdc00 +) . fromIntegral) id) . decode
