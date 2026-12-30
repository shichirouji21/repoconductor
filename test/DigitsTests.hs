{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The functions of @app/digits.c@, called by the names under which the bytestring library calls them. What they have
-- to write comes from 'show' and 'showHex' at 'Integer', which use none of them.
module DigitsTests (digitsTests) where

import Control.Monad (forM_)
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as L
import Data.Int (Int64)
import Data.List (nub)
import Data.Word (Word8, Word64)
import Foreign.C.Types
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr, minusPtr, plusPtr)
import Numeric (showHex)
import Test.Tasty
import Test.Tasty.HUnit

type Writer number = number -> Ptr Word8 -> IO (Ptr Word8)

foreign import ccall unsafe "_hs_bytestring_int_dec" intDec :: Writer CInt
foreign import ccall unsafe "_hs_bytestring_long_long_int_dec" longDec :: Writer CLLong
foreign import ccall unsafe "_hs_bytestring_uint_dec" wordDec :: Writer CUInt
foreign import ccall unsafe "_hs_bytestring_long_long_uint_dec" longWordDec :: Writer CULLong
foreign import ccall unsafe "_hs_bytestring_uint_hex" wordHex :: Writer CUInt
foreign import ccall unsafe "_hs_bytestring_long_long_uint_hex" longWordHex :: Writer CULLong
foreign import ccall unsafe "_hs_bytestring_int_dec_padded9" padded9 :: CInt -> Ptr Word8 -> IO ()
foreign import ccall unsafe "_hs_bytestring_long_long_int_dec_padded18" padded18 :: CLLong -> Ptr Word8 -> IO ()

digitsTests :: TestTree
digitsTests = testGroup "digits"
  [ testCase "signed numbers of both sizes in decimal" $ do
      writes intDec show
      writes longDec show
  , testCase "unsigned numbers of both sizes in decimal" $ do
      writes wordDec show
      writes longWordDec show
  , testCase "unsigned numbers of both sizes in hexadecimal" $ do
      writes wordHex (`showHex` "")
      writes longWordHex (`showHex` "")
  , testCase "a fixed number of digits with zeros in front" $ do
      fills 9 padded9
      fills 18 padded18
  , testCase "the library writes its numbers with them" $
      forM_ (near (toInteger (minBound :: Int64)) (toInteger (maxBound :: Int64))) $ \number -> do
        built (Builder.int64Dec (fromInteger number)) @?= show number
        built (Builder.integerDec (number * 10 ^ (30 :: Int))) @?= show (number * 10 ^ (30 :: Int))
        let word = fromInteger number :: Word64
        built (Builder.word64Hex word) @?= showHex word ""
  ]
  where built = C.unpack . L.toStrict . Builder.toLazyByteString

-- | Zero, the ends of the type, and both sides of each power of ten and sixteen that it has, with either sign.
near :: Integer -> Integer -> [Integer]
near lowest highest = nub $ filter (\number -> lowest <= number && number <= highest) $
  [lowest, lowest + 1, highest - 1, highest] ++
  [sign * (power + step) | power <- 0 : powers, step <- [-1, 0, 1], sign <- [1, -1]]
  where powers = [base ^ digits | base <- [10, 16 :: Integer], digits <- [0 .. 20 :: Int]]

writes :: forall number. (Bounded number, Integral number) => Writer number -> (Integer -> String) -> Assertion
writes writer expected =
  forM_ (near (toInteger (minBound :: number)) (toInteger (maxBound :: number))) $ \number -> do
    let text = expected number
    guarded (length text) text $ \place -> do
      end <- writer (fromInteger number) place
      (end `minusPtr` place) @?= length text

fills :: forall number. Integral number => Int -> (number -> Ptr Word8 -> IO ()) -> Assertion
fills width writer =
  forM_ (near 0 (10 ^ width - 1)) $ \number -> do
    let digits = show number
    guarded width (replicate (width - length digits) '0' ++ digits) (writer (fromInteger number))

-- | Runs a writer between bytes that it must leave alone.
guarded :: Int -> String -> (Ptr Word8 -> IO ()) -> Assertion
guarded size expected write = allocaArray (size + 2 * margin) $ \buffer -> do
  pokeArray buffer (replicate (size + 2 * margin) untouched)
  write (buffer `plusPtr` margin)
  found <- peekArray (size + 2 * margin) buffer
  let edge = replicate margin untouched
  found @?= edge ++ map (fromIntegral . fromEnum) expected ++ edge
  where margin = 32
        untouched = 0xA5 :: Word8
