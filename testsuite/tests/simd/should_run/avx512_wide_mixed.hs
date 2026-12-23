{-# LANGUAGE MagicHash, UnboxedTuples #-}

import Control.Monad (unless)
import GHC.Int
import GHC.Prim
import GHC.Word

-- | Form four products per lane. Keep the accumulator live after the dot product.
{-# NOINLINE dots #-}
dots :: Int32 -> Word8 -> Int8 -> (Int32, Int32, Int32)
dots (I32# acc) (W8# u) (I8# s) =
    let base = broadcastInt32X16# acc
        x = broadcastWord8X64# u
        y = broadcastInt8X64# s
        plain = vpdpbusd# base x y
        clipped = vpdpbusds# base x y
    in (I32# (hminInt32X16# plain), I32# (hmaxInt32X16# clipped), I32# (hsumInt32X16# base))

-- | Widen 16 bytes, then narrow the first and last lanes with saturation.
{-# NOINLINE narrow #-}
narrow :: Word8 -> (Word8, Word8, Word8)
narrow (W8# b) =
    let x = vpmovzxbd# (broadcastWord8X16# b)
        y = insertWord32X16# x (wordToWord32# 256##) 0#
        z = insertWord32X16# y (wordToWord32# 0xffffffff##) 15#
    in case unpackWord8X16# (vpmovusdb# z) of
        (# a,_,_,_,_,_,_,_,c,_,_,_,_,_,_,d #) -> (W8# a,W8# c,W8# d)

-- | Check the signed and unsigned boundaries separately.
main :: IO ()
main = do
    let inc = 4 * 255 * 127
        dec = 4 * 255 * (-128)
    unless (dots maxBound 255 127 == (maxBound + inc, maxBound, -16)) (fail "positive dot")
    unless (dots minBound 255 (-128) == (minBound + dec, minBound, 0)) (fail "negative dot")
    unless (narrow 201 == (255,201,255)) (fail "unsigned saturation")
