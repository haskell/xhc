{-# LANGUAGE MagicHash, UnboxedTuples #-}

import Control.Monad (forM_, unless)
import Data.Array.Base (UArray(..), listArray)
import Data.Bits
import GHC.Prim
import GHC.Word

-- | Construct an array with no extra elements at either end.
bytes :: [Word32] -> ByteArray#
bytes xs = case listArray (0 :: Int, length xs - 1) xs of UArray _ _ _ a -> a

-- | Read every lane, including the upper half of the vector.
{-# NOINLINE lanes #-}
lanes :: Word32X16# -> [Word32]
lanes v = case unpackWord32X16# v of
    (# a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p #) ->
        [ W32# a, W32# b, W32# c, W32# d, W32# e, W32# f, W32# g, W32# h
        , W32# i, W32# j, W32# k, W32# l, W32# m, W32# n, W32# o, W32# p ]

-- | Use the same indices twice. A gather clears the active mask bits.
{-# NOINLINE gatherTwice #-}
gatherTwice :: ByteArray# -> ByteArray# -> Word32X16# -> Word32X16#
gatherTwice a b ix =
    xorWord32X16# (gatherWord32X16Array# a ix) (gatherWord32X16Array# b ix)

-- | Read a packed table with two 16-bit entries per word.
{-# NOINLINE packed #-}
packed :: ByteArray# -> Word32X16# -> Word32X16#
packed a ix =
    let one = broadcastWord32X16# (wordToWord32# 1##)
        words32 = gatherWord32X16Array# a (srlWord32X16# ix one)
        offsets = sllWord32X16# (andWord32X16# ix one) (broadcastWord32X16# (wordToWord32# 4##))
    in andWord32X16# (srlWord32X16# words32 offsets) (broadcastWord32X16# (wordToWord32# 65535##))

-- | Compare one result with the scalar reference.
check :: String -> [Word32] -> Word32X16# -> IO ()
check label want out =
    unless (got == want) $ error (label ++ " expected " ++ show want ++ ", got " ++ show got)
  where got = lanes out

-- | Check duplicates, the final element, high bits and large shift counts.
main :: IO ()
main = do
    let table i = 0x80000001 + i * 0x9e3779b9
        more i = i * 73 + 5
        a = bytes (map table [0..767])
        b = bytes (map more [0..767])
        entry i = (table (i `div` 2) `shiftR` (16 * fromIntegral (i `mod` 2))) .&. 65535
        shift32 op x n = if n >= 32 then 0 else op x (fromIntegral n)
        counts = [0,1,2,4,8,12,16,20,24,28,30,31,32,33,0x80000000,maxBound]
        ns = indexWord32ArrayAsWord32X16# (bytes counts) 0#
    forM_ [0, 1, 41, 365] $ \start -> do
        let is = [767,0,767,1] ++ [(start + 101 * k) `mod` 768 | k <- [0..11]]
            xs = map table is
            ix = indexWord32ArrayAsWord32X16# (bytes is) 0#
            v = gatherWord32X16Array# a ix
        check "gather" xs v
        check "gather twice" (zipWith xor xs (map more is)) (gatherTwice a b ix)
        check "shift right" (zipWith (shift32 shiftR) xs counts) (srlWord32X16# v ns)
        check "shift left" (zipWith (shift32 shiftL) xs counts) (sllWord32X16# v ns)
        let js = zipWith (\i j -> 2*i + j) is (cycle [1,0,0,1])
        check "packed" (map entry js) (packed a (indexWord32ArrayAsWord32X16# (bytes js) 0#))
