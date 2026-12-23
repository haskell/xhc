{-# LANGUAGE MagicHash, UnboxedTuples #-}

import Control.Monad (unless, when)
import Data.Array.Base (UArray(..), listArray)
import Data.Maybe (fromMaybe)
import GHC.Exts (Int(..))
import GHC.IO (IO(..))
import GHC.Prim
import GHC.Word
import System.Environment (getArgs)

-- | Construct an array with no extra elements.
bytes32 :: [Word32] -> ByteArray#
bytes32 xs = case listArray (0 :: Int, length xs - 1) xs of UArray _ _ _ a -> a

-- | Construct an array of 64-bit words.
bytes64 :: [Word64] -> ByteArray#
bytes64 xs = case listArray (0 :: Int, length xs - 1) xs of UArray _ _ _ a -> a

-- | Compare bit patterns, including NaN payloads, signed zero and guard bytes.
bytes :: ByteArray# -> [Word8]
bytes a = [W8# (indexWord8Array# a i) | I# i <- [0 .. I# (sizeofByteArray# a) - 1]]

-- | Check a second access after the first instruction clears its mask.
-- Leave three extra bytes after the last complete element.
{-# NOINLINE check #-}
check :: [String] -> String -> ByteArray#
      -> (MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld)
      -> IO ()
check args label expected store =
    when (null args || take 1 args == [label]) $ do
        let n = sizeofByteArray# expected +# 3#
        result <- IO $ \s0 -> case newByteArray# n s0 of
            (# s1, out #) -> case store out s1 of
                s2 -> case setByteArray# out 0# n 165# s2 of
                    s3 -> case unsafeFreezeByteArray# out (store out s3) of
                        (# s4, a #) -> (# s4, bytes a #)
        unless (result == bytes expected ++ replicate 3 165) $
            error (label ++ ": wrong bytes " ++ show result)

-- | For repeated indices the highest lane supplies the final value.
scatter :: Int -> a -> [Int] -> [a] -> [a]
scatter n fill indices values =
    [fromMaybe fill (lookup i writes) | i <- [0 .. n - 1]]
  where
    writes = reverse (zip indices values)

-- | With -fcheck-prim-bounds, pass an instruction name and either
-- "end" or "sign" to check a bad index in the final lane.
main :: IO ()
main = do
    args <- getArgs
    let xs = [0x80000000, 0x7fc00123, 0xff800000, 0x7f800000] ++ [1..15]
        ys = [0x8000000000000000, 0x7ff8000000000123, 0xfff0000000000000,
              0x7ff0000000000000] ++ [1..15]
        t32 = bytes32 xs
        t64 = bytes64 ys
        is8 = [18,0,1,3,7,2,12,18]
        is16 = is8 ++ [8,6,9,10,4,0,17,6]
        indices :: Num a => a -> [Int] -> [a]
        indices sign is = case args of
            [_, "end"]  -> replace 19
            [_, "sign"] -> replace sign
            _           -> map fromIntegral is
          where
            replace x = map fromIntegral (take (length is - 1) is) ++ [x]
        i16 = indexWord32ArrayAsWord32X16# (bytes32 (indices 0x80000000 is16)) 0#
        i8 = indexWord32ArrayAsWord32X8# (bytes32 (indices 0x80000000 is8)) 0#
        q8 = indexWord64ArrayAsWord64X8# (bytes64 (indices 0x8000000000000000 is8)) 0#
        gathered32 is = bytes32 (map (xs !!) is)
        gathered64 = bytes64 (map (ys !!) is8)
        scattered32 is = bytes32 (scatter 19 0xa5a5a5a5 is xs)
        scattered64 = bytes64 (scatter 19 0xa5a5a5a5a5a5a5a5 is8 ys)
    check args "vpgatherdd" (gathered32 is16) $ \out s ->
        writeWord32ArrayAsWord32X16# out 0# (gatherWord32X16Array# t32 i16) s
    check args "vpgatherqd" (gathered32 is8) $ \out s ->
        writeWord32ArrayAsWord32X8# out 0# (vpgatherqd# t32 q8) s
    check args "vpgatherdq" gathered64 $ \out s ->
        writeWord64ArrayAsWord64X8# out 0# (vpgatherdq# t64 i8) s
    check args "vpgatherqq" gathered64 $ \out s ->
        writeWord64ArrayAsWord64X8# out 0# (vpgatherqq# t64 q8) s
    check args "vgatherdps" (gathered32 is16) $ \out s ->
        writeFloatArrayAsFloatX16# out 0# (vgatherdps# t32 i16) s
    check args "vgatherqps" (gathered32 is8) $ \out s ->
        writeFloatArrayAsFloatX8# out 0# (vgatherqps# t32 q8) s
    check args "vgatherdpd" gathered64 $ \out s ->
        writeDoubleArrayAsDoubleX8# out 0# (vgatherdpd# t64 i8) s
    check args "vgatherqpd" gathered64 $ \out s ->
        writeDoubleArrayAsDoubleX8# out 0# (vgatherqpd# t64 q8) s
    check args "vpscatterdd" (scattered32 is16) $ \out s ->
        vpscatterdd# out i16 (indexWord32ArrayAsWord32X16# t32 0#) s
    check args "vpscatterqd" (scattered32 is8) $ \out s ->
        vpscatterqd# out q8 (indexWord32ArrayAsWord32X8# t32 0#) s
    check args "vpscatterdq" scattered64 $ \out s ->
        vpscatterdq# out i8 (indexWord64ArrayAsWord64X8# t64 0#) s
    check args "vpscatterqq" scattered64 $ \out s ->
        vpscatterqq# out q8 (indexWord64ArrayAsWord64X8# t64 0#) s
    check args "vscatterdps" (scattered32 is16) $ \out s ->
        vscatterdps# out i16 (indexFloatArrayAsFloatX16# t32 0#) s
    check args "vscatterdpd" scattered64 $ \out s ->
        vscatterdpd# out i8 (indexDoubleArrayAsDoubleX8# t64 0#) s
