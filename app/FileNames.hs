-- | Lossless conversions shared by filesystem and process boundaries.
module FileNames (asBytes, fileName, argument) where

import Control.Exception (IOException, evaluate, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import GHC.Foreign (peekCStringLen, withCStringLen)
import GHC.IO.Encoding (TextEncoding, getFileSystemEncoding, getForeignEncoding)

-- | The string that becomes exactly these bytes as an argument of a process; none when there is no such string.
-- Arguments are encoded with the foreign encoding, which leaves out what it cannot represent without a word: a branch
-- name would lose a byte and could become the name of another branch.
argument :: ByteString -> IO (Maybe String)
argument bytes = getForeignEncoding >>= exactly bytes

-- | The string that names this path to the file system.
fileName :: ByteString -> IO (Maybe FilePath)
fileName bytes = getFileSystemEncoding >>= exactly bytes

exactly :: ByteString -> TextEncoding -> IO (Maybe String)
exactly bytes encoding
  | C.all (< '\x80') bytes = return (Just (C.unpack bytes))
  | otherwise = do
      attempt <- try $ do
        string <- B.useAsCStringLen bytes (peekCStringLen encoding) >>= \s -> evaluate (length s) >> return s
        back <- withCStringLen encoding string B.packCStringLen
        return (string, back)
      return $ case attempt :: Either IOException (String, ByteString) of
        Right (string, back) | back == bytes -> Just string
        _                                    -> Nothing

-- | A string that was read from the terminal as the bytes that were typed.
asBytes :: String -> IO ByteString
asBytes string = getFileSystemEncoding >>= \encoding -> withCStringLen encoding string B.packCStringLen
