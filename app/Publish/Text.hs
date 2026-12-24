{-# LANGUAGE OverloadedStrings #-}

-- | Text for the screen, made from bytes that nobody vouches for.
module Publish.Text
  (Charset(..), showName, showRepository, showText, maskAddress, maskSecrets, maskAddressesIn, addressSecrets, pathBytes, pathString) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (GeneralCategory(..), chr, generalCategory, isAlphaNum, isDigit, isHexDigit, isPrint, isSpace, ord, toLower)
import Data.List (sortOn)
import Data.Ord (Down(..))
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Word (Word8)
import Numeric (readHex, showHex)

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

-- ---------------------------------------------------------------------------
-- Secrets in addresses

-- | An address without its secret: for HTTP and HTTPS the whole user part, elsewhere the password.
maskAddress :: ByteString -> ByteString
maskAddress address = case userPart address of
  Nothing -> address
  Just (before, user, after) -> before <> masked <> after
    where
      (name, password) = C.break (== ':') user
      masked | overHttp before    = "***"
             | B.null password    = name
             | otherwise          = name <> ":***"

-- | Text in which every secret of the given addresses is masked, in the form it has there and decoded.
maskSecrets :: [ByteString] -> ByteString -> ByteString
maskSecrets addresses text = foldl hide text (sortOn (Down . B.length) secrets)
  where
    secrets = addressSecrets addresses
    hide current secret = B.intercalate "***" (splitOn secret current)

addressSecrets :: [ByteString] -> [ByteString]
addressSecrets addresses =
  filter (not . B.null) (concat [[secret, percentDecoded secret] | secret <- concatMap secretsOf addresses])

-- | Text in which everything that looks like an address is masked; for when the repository's own are not known.
maskAddressesIn :: ByteString -> ByteString
maskAddressesIn text = case C.span separates text of
  (space, rest)
    | B.null rest -> space
    | otherwise   -> let (word, more) = C.break separates rest in space <> maskAddress word <> maskAddressesIn more
  where separates char = isSpace char || char `elem` ("'\"<>()" :: String)

secretsOf :: ByteString -> [ByteString]
secretsOf address = case userPart address of
  Nothing -> []
  Just (before, user, _)
    | overHttp before -> [user, name, password]
    | otherwise       -> [password]
    where (name, rest) = C.break (== ':') user
          password = B.drop 1 rest

-- | The parts of @scheme://user\@host...@ around the user part, when there is one.
userPart :: ByteString -> Maybe (ByteString, ByteString, ByteString)
userPart address
  | B.null rest || not (C.all schemeCharacter scheme) = Nothing
  | otherwise = case C.elemIndexEnd '@' authority of
      Nothing -> Nothing
      Just at -> Just (scheme <> "://", B.take at authority, B.drop at (B.drop 3 rest))
  where
    (scheme, rest) = B.breakSubstring "://" address
    authority = C.takeWhile (`notElem` ("/?#" :: String)) (B.drop 3 rest)
    schemeCharacter char = isAlphaNum char || char `elem` ("+-.:" :: String)

overHttp :: ByteString -> Bool
overHttp before = any (`B.isSuffixOf` C.map toLower before) ["http://", "https://"]

percentDecoded :: ByteString -> ByteString
percentDecoded text = case C.uncons text of
  Just ('%', rest)
    | B.length digits == 2 && C.all isHexDigit digits, [(value, "")] <- readHex (C.unpack digits) ->
        C.cons (chr value) (percentDecoded (B.drop 2 rest))
    where digits = B.take 2 rest
  Just (char, rest) -> C.cons char (percentDecoded rest)
  Nothing -> ""

splitOn :: ByteString -> ByteString -> [ByteString]
splitOn separator text = case B.breakSubstring separator text of
  (before, rest) | B.null rest -> [before]
                 | otherwise   -> before : splitOn separator (B.drop (B.length separator) rest)
