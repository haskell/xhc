{-# LANGUAGE MagicHash, UnboxedTuples #-}

import Control.Monad (forM_, unless)
import Data.Array.Base (UArray(..), listArray)
import Data.Bits (popCount)
import GHC.Prim
import GHC.Word

-- | Count the bits in each lane independently.
{-# NOINLINE counts #-}
counts :: [Word64] -> [Word64]
counts xs = case listArray (0 :: Int, 7) xs of
    UArray _ _ _ a ->
        case unpackWord64X8# (popCntWord64X8# (indexWord64ArrayAsWord64X8# a 0#)) of
            (# a0, a1, a2, a3, a4, a5, a6, a7 #) ->
                [W64# a0, W64# a1, W64# a2, W64# a3, W64# a4, W64# a5, W64# a6, W64# a7]

-- | Move the high-bit and full-width inputs through all lanes.
main :: IO ()
main = do
    let xs = [0, maxBound, 0x8000000000000000, 3, 0x100000007, 0xffffffff, 127, 0x7fffffffffffffff]
    forM_ [0..7] $ \offset -> do
        let input = take 8 (drop offset (cycle xs))
            want = map (fromIntegral . popCount) input
            got = counts input
        unless (got == want) $ error ("popCnt expected " ++ show want ++ ", got " ++ show got)
