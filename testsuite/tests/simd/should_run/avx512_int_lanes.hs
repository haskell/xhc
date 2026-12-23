{-# LANGUAGE FlexibleContexts, MagicHash, ScopedTypeVariables, UnboxedTuples #-}

import Control.Monad (unless)
import Data.Array.Base (IArray, UArray(..), listArray)
import GHC.Int
import GHC.Prim
import GHC.Word

-- The two inputs have disjoint elements. Negative signed values and unsigned
-- values with the top bit set distinguish signed and unsigned division.
type Results a = ([a], [a], [a], [a], [a], [a])

check :: forall a. (Integral a, Bounded a, Show a, IArray UArray a)
      => String -> Int -> (ByteArray# -> ByteArray# -> Results a) -> IO ()
check name n ops = do
  let xs | (minBound :: a) < 0 = take n [minBound + 1 ..]
         | otherwise = take n [maxBound, maxBound - 1 ..]
      ys = take n [3 ..]
      bytes :: [a] -> ByteArray#
      bytes zs = case listArray (0 :: Int, n - 1) zs of UArray _ _ _ a -> a
      (v, p, i, s, q, r) = ops (bytes xs) (bytes ys)
      at = n `quot` 2
      indices = [(13 * k + k `quot` 4) `mod` (2 * n) | k <- [0 .. n-1]]
      expect label want got = unless (want == got) $
        error (name ++ " " ++ label ++ " expected " ++ show want ++ ", got " ++ show got)
  expect "unpack" xs v
  expect "pack" (reverse ys) p
  expect "insert" (take at xs ++ drop (n - 1) ys ++ drop (at + 1) xs) i
  expect "shuffle" (map ((xs ++ ys) !!) indices) s
  expect "quot" (zipWith quot xs ys) q
  expect "rem" (zipWith rem xs ys) r

main :: IO ()
main = do
  check "Int8X64" 64 opsInt8X64
  check "Int16X32" 32 opsInt16X32
  check "Int32X16" 16 opsInt32X16
  check "Int64X8" 8 opsInt64X8
  check "Word8X64" 64 opsWord8X64
  check "Word16X32" 32 opsWord16X32
  check "Word32X16" 16 opsWord32X16
  check "Word64X8" 8 opsWord64X8

opsInt8X64 :: ByteArray# -> ByteArray# -> Results Int8
opsInt8X64 a b = case unpackInt8X64# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
    , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31
    , z32, z33, z34, z35, z36, z37, z38, z39, z40, z41, z42, z43, z44, z45, z46, z47
    , z48, z49, z50, z51, z52, z53, z54, z55, z56, z57, z58, z59, z60, z61, z62, z63 #) ->
    ( unpack x
    , unpack (packInt8X64#
        (# z63, z62, z61, z60, z59, z58, z57, z56, z55, z54, z53, z52, z51, z50, z49, z48
        , z47, z46, z45, z44, z43, z42, z41, z40, z39, z38, z37, z36, z35, z34, z33, z32
        , z31, z30, z29, z28, z27, z26, z25, z24, z23, z22, z21, z20, z19, z18, z17, z16
        , z15, z14, z13, z12, z11, z10, z9, z8, z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertInt8X64# x z63 32#)
    , unpack (shuffleInt8X64# x y
        (# 0#, 13#, 26#, 39#, 53#, 66#, 79#, 92#, 106#, 119#, 4#, 17#, 31#, 44#, 57#, 70#
        , 84#, 97#, 110#, 123#, 9#, 22#, 35#, 48#, 62#, 75#, 88#, 101#, 115#, 0#, 13#, 26#
        , 40#, 53#, 66#, 79#, 93#, 106#, 119#, 4#, 18#, 31#, 44#, 57#, 71#, 84#, 97#, 110#
        , 124#, 9#, 22#, 35#, 49#, 62#, 75#, 88#, 102#, 115#, 0#, 13#, 27#, 40#, 53#, 66# #))
    , unpack (quotInt8X64# x y)
    , unpack (remInt8X64# x y) )
  where
    x = indexInt8ArrayAsInt8X64# a 0#
    y = indexInt8ArrayAsInt8X64# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackInt8X64# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
        , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31
        , z32, z33, z34, z35, z36, z37, z38, z39, z40, z41, z42, z43, z44, z45, z46, z47
        , z48, z49, z50, z51, z52, z53, z54, z55, z56, z57, z58, z59, z60, z61, z62, z63 #) ->
        [ I8# z0, I8# z1, I8# z2, I8# z3, I8# z4, I8# z5, I8# z6, I8# z7
        , I8# z8, I8# z9, I8# z10, I8# z11, I8# z12, I8# z13, I8# z14, I8# z15
        , I8# z16, I8# z17, I8# z18, I8# z19, I8# z20, I8# z21, I8# z22, I8# z23
        , I8# z24, I8# z25, I8# z26, I8# z27, I8# z28, I8# z29, I8# z30, I8# z31
        , I8# z32, I8# z33, I8# z34, I8# z35, I8# z36, I8# z37, I8# z38, I8# z39
        , I8# z40, I8# z41, I8# z42, I8# z43, I8# z44, I8# z45, I8# z46, I8# z47
        , I8# z48, I8# z49, I8# z50, I8# z51, I8# z52, I8# z53, I8# z54, I8# z55
        , I8# z56, I8# z57, I8# z58, I8# z59, I8# z60, I8# z61, I8# z62, I8# z63 ]

opsInt16X32 :: ByteArray# -> ByteArray# -> Results Int16
opsInt16X32 a b = case unpackInt16X32# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
    , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31 #) ->
    ( unpack x
    , unpack (packInt16X32#
        (# z31, z30, z29, z28, z27, z26, z25, z24, z23, z22, z21, z20, z19, z18, z17, z16
        , z15, z14, z13, z12, z11, z10, z9, z8, z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertInt16X32# x z31 16#)
    , unpack (shuffleInt16X32# x y
        (# 0#, 13#, 26#, 39#, 53#, 2#, 15#, 28#, 42#, 55#, 4#, 17#, 31#, 44#, 57#, 6#
        , 20#, 33#, 46#, 59#, 9#, 22#, 35#, 48#, 62#, 11#, 24#, 37#, 51#, 0#, 13#, 26# #))
    , unpack (quotInt16X32# x y)
    , unpack (remInt16X32# x y) )
  where
    x = indexInt16ArrayAsInt16X32# a 0#
    y = indexInt16ArrayAsInt16X32# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackInt16X32# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
        , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31 #) ->
        [ I16# z0, I16# z1, I16# z2, I16# z3, I16# z4, I16# z5, I16# z6, I16# z7
        , I16# z8, I16# z9, I16# z10, I16# z11, I16# z12, I16# z13, I16# z14, I16# z15
        , I16# z16, I16# z17, I16# z18, I16# z19, I16# z20, I16# z21, I16# z22, I16# z23
        , I16# z24, I16# z25, I16# z26, I16# z27, I16# z28, I16# z29, I16# z30, I16# z31 ]

opsInt32X16 :: ByteArray# -> ByteArray# -> Results Int32
opsInt32X16 a b = case unpackInt32X16# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15 #) ->
    -- Keep the quotient live across the remainder calls. Reconstruct
    -- the dividend so that a lost upper lane also fails the first check.
    case quotInt32X16# x y of { q ->
    case remInt32X16# x y of { r ->
    ( unpack (plusInt32X16# (timesInt32X16# q y) r)
    , unpack (packInt32X16#
        (# z15, z14, z13, z12, z11, z10, z9, z8, z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertInt32X16# x z15 8#)
    , unpack (shuffleInt32X16# x y
        (# 0#, 13#, 26#, 7#, 21#, 2#, 15#, 28#, 10#, 23#, 4#, 17#, 31#, 12#, 25#, 6# #))
    , unpack q
    , unpack r ) } }
  where
    x = indexInt32ArrayAsInt32X16# a 0#
    y = indexInt32ArrayAsInt32X16# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackInt32X16# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15 #) ->
        [ I32# z0, I32# z1, I32# z2, I32# z3, I32# z4, I32# z5, I32# z6, I32# z7
        , I32# z8, I32# z9, I32# z10, I32# z11, I32# z12, I32# z13, I32# z14, I32# z15 ]

opsInt64X8 :: ByteArray# -> ByteArray# -> Results Int64
opsInt64X8 a b = case unpackInt64X8# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7 #) ->
    ( unpack x
    , unpack (packInt64X8#
        (# z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertInt64X8# x z7 4#)
    , unpack (shuffleInt64X8# x y
        (# 0#, 13#, 10#, 7#, 5#, 2#, 15#, 12# #))
    , unpack (quotInt64X8# x y)
    , unpack (remInt64X8# x y) )
  where
    x = indexInt64ArrayAsInt64X8# a 0#
    y = indexInt64ArrayAsInt64X8# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackInt64X8# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7 #) ->
        [ I64# z0, I64# z1, I64# z2, I64# z3, I64# z4, I64# z5, I64# z6, I64# z7 ]

opsWord8X64 :: ByteArray# -> ByteArray# -> Results Word8
opsWord8X64 a b = case unpackWord8X64# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
    , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31
    , z32, z33, z34, z35, z36, z37, z38, z39, z40, z41, z42, z43, z44, z45, z46, z47
    , z48, z49, z50, z51, z52, z53, z54, z55, z56, z57, z58, z59, z60, z61, z62, z63 #) ->
    ( unpack x
    , unpack (packWord8X64#
        (# z63, z62, z61, z60, z59, z58, z57, z56, z55, z54, z53, z52, z51, z50, z49, z48
        , z47, z46, z45, z44, z43, z42, z41, z40, z39, z38, z37, z36, z35, z34, z33, z32
        , z31, z30, z29, z28, z27, z26, z25, z24, z23, z22, z21, z20, z19, z18, z17, z16
        , z15, z14, z13, z12, z11, z10, z9, z8, z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertWord8X64# x z63 32#)
    , unpack (shuffleWord8X64# x y
        (# 0#, 13#, 26#, 39#, 53#, 66#, 79#, 92#, 106#, 119#, 4#, 17#, 31#, 44#, 57#, 70#
        , 84#, 97#, 110#, 123#, 9#, 22#, 35#, 48#, 62#, 75#, 88#, 101#, 115#, 0#, 13#, 26#
        , 40#, 53#, 66#, 79#, 93#, 106#, 119#, 4#, 18#, 31#, 44#, 57#, 71#, 84#, 97#, 110#
        , 124#, 9#, 22#, 35#, 49#, 62#, 75#, 88#, 102#, 115#, 0#, 13#, 27#, 40#, 53#, 66# #))
    , unpack (quotWord8X64# x y)
    , unpack (remWord8X64# x y) )
  where
    x = indexWord8ArrayAsWord8X64# a 0#
    y = indexWord8ArrayAsWord8X64# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackWord8X64# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
        , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31
        , z32, z33, z34, z35, z36, z37, z38, z39, z40, z41, z42, z43, z44, z45, z46, z47
        , z48, z49, z50, z51, z52, z53, z54, z55, z56, z57, z58, z59, z60, z61, z62, z63 #) ->
        [ W8# z0, W8# z1, W8# z2, W8# z3, W8# z4, W8# z5, W8# z6, W8# z7
        , W8# z8, W8# z9, W8# z10, W8# z11, W8# z12, W8# z13, W8# z14, W8# z15
        , W8# z16, W8# z17, W8# z18, W8# z19, W8# z20, W8# z21, W8# z22, W8# z23
        , W8# z24, W8# z25, W8# z26, W8# z27, W8# z28, W8# z29, W8# z30, W8# z31
        , W8# z32, W8# z33, W8# z34, W8# z35, W8# z36, W8# z37, W8# z38, W8# z39
        , W8# z40, W8# z41, W8# z42, W8# z43, W8# z44, W8# z45, W8# z46, W8# z47
        , W8# z48, W8# z49, W8# z50, W8# z51, W8# z52, W8# z53, W8# z54, W8# z55
        , W8# z56, W8# z57, W8# z58, W8# z59, W8# z60, W8# z61, W8# z62, W8# z63 ]

opsWord16X32 :: ByteArray# -> ByteArray# -> Results Word16
opsWord16X32 a b = case unpackWord16X32# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
    , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31 #) ->
    ( unpack x
    , unpack (packWord16X32#
        (# z31, z30, z29, z28, z27, z26, z25, z24, z23, z22, z21, z20, z19, z18, z17, z16
        , z15, z14, z13, z12, z11, z10, z9, z8, z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertWord16X32# x z31 16#)
    , unpack (shuffleWord16X32# x y
        (# 0#, 13#, 26#, 39#, 53#, 2#, 15#, 28#, 42#, 55#, 4#, 17#, 31#, 44#, 57#, 6#
        , 20#, 33#, 46#, 59#, 9#, 22#, 35#, 48#, 62#, 11#, 24#, 37#, 51#, 0#, 13#, 26# #))
    , unpack (quotWord16X32# x y)
    , unpack (remWord16X32# x y) )
  where
    x = indexWord16ArrayAsWord16X32# a 0#
    y = indexWord16ArrayAsWord16X32# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackWord16X32# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15
        , z16, z17, z18, z19, z20, z21, z22, z23, z24, z25, z26, z27, z28, z29, z30, z31 #) ->
        [ W16# z0, W16# z1, W16# z2, W16# z3, W16# z4, W16# z5, W16# z6, W16# z7
        , W16# z8, W16# z9, W16# z10, W16# z11, W16# z12, W16# z13, W16# z14, W16# z15
        , W16# z16, W16# z17, W16# z18, W16# z19, W16# z20, W16# z21, W16# z22, W16# z23
        , W16# z24, W16# z25, W16# z26, W16# z27, W16# z28, W16# z29, W16# z30, W16# z31 ]

opsWord32X16 :: ByteArray# -> ByteArray# -> Results Word32
opsWord32X16 a b = case unpackWord32X16# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15 #) ->
    ( unpack x
    , unpack (packWord32X16#
        (# z15, z14, z13, z12, z11, z10, z9, z8, z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertWord32X16# x z15 8#)
    , unpack (shuffleWord32X16# x y
        (# 0#, 13#, 26#, 7#, 21#, 2#, 15#, 28#, 10#, 23#, 4#, 17#, 31#, 12#, 25#, 6# #))
    , unpack (quotWord32X16# x y)
    , unpack (remWord32X16# x y) )
  where
    x = indexWord32ArrayAsWord32X16# a 0#
    y = indexWord32ArrayAsWord32X16# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackWord32X16# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15 #) ->
        [ W32# z0, W32# z1, W32# z2, W32# z3, W32# z4, W32# z5, W32# z6, W32# z7
        , W32# z8, W32# z9, W32# z10, W32# z11, W32# z12, W32# z13, W32# z14, W32# z15 ]

opsWord64X8 :: ByteArray# -> ByteArray# -> Results Word64
opsWord64X8 a b = case unpackWord64X8# y of
  (# z0, z1, z2, z3, z4, z5, z6, z7 #) ->
    ( unpack x
    , unpack (packWord64X8#
        (# z7, z6, z5, z4, z3, z2, z1, z0 #))
    , unpack (insertWord64X8# x z7 4#)
    , unpack (shuffleWord64X8# x y
        (# 0#, 13#, 10#, 7#, 5#, 2#, 15#, 12# #))
    , unpack (quotWord64X8# x y)
    , unpack (remWord64X8# x y) )
  where
    x = indexWord64ArrayAsWord64X8# a 0#
    y = indexWord64ArrayAsWord64X8# b 0#
    {-# NOINLINE unpack #-}
    unpack v = case unpackWord64X8# v of
      (# z0, z1, z2, z3, z4, z5, z6, z7 #) ->
        [ W64# z0, W64# z1, W64# z2, W64# z3, W64# z4, W64# z5, W64# z6, W64# z7 ]
