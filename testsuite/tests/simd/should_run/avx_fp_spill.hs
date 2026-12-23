{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import Control.Monad (unless)
import Foreign.Marshal.Array (peekArray, withArray)
import GHC.Exts (Ptr(..))
import GHC.IO (IO(..))
import GHC.Prim

foreign import ccall unsafe "avx_fp_clobber" clobber :: IO ()

-- | Keep twenty YMM values live across a C call, then reverse both arrays.
{-# NOINLINE reverseBlocks #-}
reverseBlocks :: Ptr Float -> Ptr Double -> IO ()
reverseBlocks (Ptr p) (Ptr q) = IO $ \s0 ->
  let IO call = clobber in
  case readFloatX8OffAddr# p 0# s0 of { (# s1, x0 #) ->
  case readDoubleX4OffAddr# q 0# s1 of { (# s2, y0 #) ->
  case readFloatX8OffAddr# p 1# s2 of { (# s3, x1 #) ->
  case readDoubleX4OffAddr# q 1# s3 of { (# s4, y1 #) ->
  case readFloatX8OffAddr# p 2# s4 of { (# s5, x2 #) ->
  case readDoubleX4OffAddr# q 2# s5 of { (# s6, y2 #) ->
  case readFloatX8OffAddr# p 3# s6 of { (# s7, x3 #) ->
  case readDoubleX4OffAddr# q 3# s7 of { (# s8, y3 #) ->
  case readFloatX8OffAddr# p 4# s8 of { (# s9, x4 #) ->
  case readDoubleX4OffAddr# q 4# s9 of { (# s10, y4 #) ->
  case readFloatX8OffAddr# p 5# s10 of { (# s11, x5 #) ->
  case readDoubleX4OffAddr# q 5# s11 of { (# s12, y5 #) ->
  case readFloatX8OffAddr# p 6# s12 of { (# s13, x6 #) ->
  case readDoubleX4OffAddr# q 6# s13 of { (# s14, y6 #) ->
  case readFloatX8OffAddr# p 7# s14 of { (# s15, x7 #) ->
  case readDoubleX4OffAddr# q 7# s15 of { (# s16, y7 #) ->
  case readFloatX8OffAddr# p 8# s16 of { (# s17, x8 #) ->
  case readDoubleX4OffAddr# q 8# s17 of { (# s18, y8 #) ->
  case readFloatX8OffAddr# p 9# s18 of { (# s19, x9 #) ->
  case readDoubleX4OffAddr# q 9# s19 of { (# s20, y9 #) ->
  case call s20 of { (# s21, () #) ->
  case writeFloatX8OffAddr# p 0# x9 s21 of { s22 ->
  case writeDoubleX4OffAddr# q 0# y9 s22 of { s23 ->
  case writeFloatX8OffAddr# p 1# x8 s23 of { s24 ->
  case writeDoubleX4OffAddr# q 1# y8 s24 of { s25 ->
  case writeFloatX8OffAddr# p 2# x7 s25 of { s26 ->
  case writeDoubleX4OffAddr# q 2# y7 s26 of { s27 ->
  case writeFloatX8OffAddr# p 3# x6 s27 of { s28 ->
  case writeDoubleX4OffAddr# q 3# y6 s28 of { s29 ->
  case writeFloatX8OffAddr# p 4# x5 s29 of { s30 ->
  case writeDoubleX4OffAddr# q 4# y5 s30 of { s31 ->
  case writeFloatX8OffAddr# p 5# x4 s31 of { s32 ->
  case writeDoubleX4OffAddr# q 5# y4 s32 of { s33 ->
  case writeFloatX8OffAddr# p 6# x3 s33 of { s34 ->
  case writeDoubleX4OffAddr# q 6# y3 s34 of { s35 ->
  case writeFloatX8OffAddr# p 7# x2 s35 of { s36 ->
  case writeDoubleX4OffAddr# q 7# y2 s36 of { s37 ->
  case writeFloatX8OffAddr# p 8# x1 s37 of { s38 ->
  case writeDoubleX4OffAddr# q 8# y1 s38 of { s39 ->
  case writeFloatX8OffAddr# p 9# x0 s39 of { s40 ->
  case writeDoubleX4OffAddr# q 9# y0 s40 of { s41 ->
  (# s41, () #)
  } } } } } } } } } } } } } } } } } } } }
  } } } } } } } } } } } } } } } } } } } } }

-- | Check every lane after the call and after the spills.
main :: IO ()
main = do
  let floats = [[fromIntegral (8 * i + j) + 0.25 | j <- [0..7]] | i <- [0..9 :: Int]]
      doubles = [[fromIntegral (4 * i + j) + 0.125 | j <- [0..3]] | i <- [0..9 :: Int]]
  withArray (concat floats) $ \p -> withArray (concat doubles) $ \q -> do
    reverseBlocks p q
    actualFloats <- peekArray 80 p
    actualDoubles <- peekArray 40 q
    unless (actualFloats == concat (reverse floats)) (fail (show actualFloats))
    unless (actualDoubles == concat (reverse doubles)) (fail (show actualDoubles))
