{-# LANGUAGE MagicHash, UnboxedTuples #-}

import Control.Monad (unless)
import Data.Array.Base (UArray(..), listArray)
import GHC.Exts
import GHC.Prim
import GHC.Word

-- | Take the last byte after moving a constant between vector types.
{-# NOINLINE highByte #-}
highByte :: Word8
highByte =
    case unpackWord8X64# (bitcastWord64X8ToWord8X64#
           (broadcastWord64X8# (wordToWord64# 0x7f66554433221100##))) of
        (# _,_,_,_,_,_,_,_, _,_,_,_,_,_,_,_
         , _,_,_,_,_,_,_,_, _,_,_,_,_,_,_,_
         , _,_,_,_,_,_,_,_, _,_,_,_,_,_,_,_
         , _,_,_,_,_,_,_,_, _,_,_,_,_,_,_,b #) -> W8# b

-- | Check both ends of a mask and the zeros above the active lanes.
{-# NOINLINE mask #-}
mask :: [Word32] -> Word
mask xs = case listArray (0 :: Int, 15) xs of
    UArray _ _ _ a ->
        let x = indexWord32ArrayAsWord32X16# a 0#
            k = broadcastWord32X16# (wordToWord32# 7##)
        in W# (vpcmpud# x k 1#)

-- | Reduce equal values with different signs. The second operand wins.
{-# NOINLINE zeros #-}
zeros :: [Double] -> (Double, Double)
zeros xs = case listArray (0 :: Int, 7) xs of
    UArray _ _ _ a ->
        let x = indexDoubleArrayAsDoubleX8# a 0#
        in (D# (hminDoubleX8# x), D# (hmaxDoubleX8# x))

-- | Select two groups of lanes and check the reduction order.
main :: IO ()
main = do
    unless (highByte == 0x7f) (fail "high byte")
    unless (mask (0 : replicate 14 maxBound ++ [5]) == 0x8001) (fail "mask")
    let (lo, hi) = zeros (replicate 7 0 ++ [-0.0])
    unless (isNegativeZero lo && isNegativeZero hi) (fail "signed zero")
    let v = insertFloatX16# (broadcastFloatX16# 1.0#) 3.0# 15#
    unless (F# (hsumFloatX16# v) == 18) (fail "sum")
    let w = bitcastFloatX16ToWord32X16# v
        packed = vpcompressd# 0x8001## w
        expanded = vpexpandd# 0x30## packed
        z = bitcastWord32X16ToFloatX16# expanded
    case unpackFloatX16# z of
        (# a,_,_,_,b,c,_,_,_,_,_,_,_,_,_,d #) ->
            unless ([F# a,F# b,F# c,F# d] == [0,1,3,0]) (fail "mask expansion")
