{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- These scalar loops contain no SIMD primops.
module Main where

import Control.Monad (forM_, unless)
import Data.Int (Int32)
import Data.Word (Word32)
import GHC.Exts
import GHC.IO (IO(..))

-- | Sum 32-bit elements with a nonzero seed and a constant factor.
{-# NOINLINE scaled #-}
scaled :: ByteArray# -> Int# -> Int# -> Int32#
scaled a start n = go start (intToInt32# 19#)
  where
    go i s
      | isTrue# (i >=# n) = s
      | otherwise =
          let x = timesInt32# (indexInt32Array# a i) (intToInt32# 7#)
          in go (i +# 1#) (plusInt32# s x)

-- | Use the opposite branch order and a full-width accumulator.
{-# NOINLINE sumInts #-}
sumInts :: ByteArray# -> Int# -> Int# -> Int#
sumInts a start n = go start 0#
  where
    go i s
      | isTrue# (i <# n) = go (i +# 1#) (indexIntArray# a i +# s)
      | otherwise = s

-- | Store distinguishable values beyond each slice.
data Input = Input ByteArray#

-- | Include signed overflow in the sums.
value :: Int -> Int
value i = 1103515245 * i + 12345

-- | Write 512 32-bit cells.
input :: IO Input
input = IO $ \s -> case newByteArray# 2048# s of
    (# s0, arr #) ->
      let fill i st
            | isTrue# (i ==# 512#) = case unsafeFreezeByteArray# arr st of
                (# st', a #) -> (# st', Input a #)
            | otherwise = case value (I# i) of
                I# x -> fill (i +# 1#) (writeInt32Array# arr i (intToInt32# x) st)
      in fill 0# s0

-- | Read two consecutive 32-bit cells as one little-endian Int.
value64 :: Int -> Int
value64 i = fromIntegral (fromIntegral (value (2*i)) :: Word32)
            + 4294967296 * value (2*i + 1)

-- | Cover short inputs, misaligned starts, every tail size and empty slices.
main :: IO ()
main = do
    Input a <- input
    forM_ [0, 1, 7, 16, maxBound] $ \start@(I# i) ->
      forM_ [-1..160] $ \end@(I# n) -> do
        let is = [start .. end - 1]
            want32 = 19 + 7 * sum (map (fromIntegral . value) is) :: Int32
            want64 = sum (map value64 is)
            got32 = I# (int32ToInt# (scaled a i n))
            got64 = I# (sumInts a i n)
        unless (got32 == fromIntegral want32 && got64 == want64) $
          error (show (start, end, got32, want32, got64, want64))
