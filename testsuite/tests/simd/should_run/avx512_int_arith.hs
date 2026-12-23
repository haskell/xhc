{-# LANGUAGE MagicHash, UnboxedTuples #-}

import Control.Monad (unless)
import Data.Bits
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Array
import Foreign.Storable
import GHC.Exts
import GHC.IO (IO(..))
import GHC.Int
import GHC.Prim
import GHC.Word

-- | Compare every lane with the scalar operation at the same width.
-- Offset both buffers by one scalar to exercise unaligned moves.
check :: (Bits a, Bounded a, Integral a, Show a, Storable a)
      => String -> (a -> Addr# -> Addr# -> IO ()) -> IO ()
check label run = do
  let k = maxBound - 5
      n = 64 `div` sizeOf k
      xs = take n (minBound : maxBound : 0 : (-1) : map fromInteger [37, 74 ..])
      ys = take n (3 : 7 : maxBound : minBound : map fromInteger [97, 150 ..])
      binary = [("+", (+)), ("-", (-)), ("*", (*)), ("min", min), ("max", max),
                ("and", (.&.)), ("or", (.|.)), ("xor", xor)]
      expected = [("broadcast", replicate n k)]
              ++ [(name, zipWith op xs ys) | (name, op) <- binary]
              ++ [(name, map op xs) | isSigned k, (name, op) <- [("negate", negate), ("abs", abs)]]
  allocaBytesAligned (128 + sizeOf k) 64 $ \src ->
    allocaBytesAligned (64 * length expected + sizeOf k) 64 $ \dst -> do
      let input = advancePtr src 1
          output = advancePtr dst 1
      pokeArray input (xs ++ ys)
      case (input, output) of
        (Ptr p, Ptr q) -> run k p q
      sequence_ [do got <- peekArray n (advancePtr output (i * n))
                    unless (got == want) $
                      fail (label ++ " " ++ name ++ " expected " ++ show want ++ ", got " ++ show got)
                | (i, (name, want)) <- zip [0..] expected]
{-# NOINLINE check #-}

main :: IO ()
main = do
  check "Int8X64" $ \(I8# k) p q -> do
    let x = indexInt8X64OffAddr# p 0#
        y = indexInt8X64OffAddr# p 1#
        put i v = IO $ \s -> (# writeInt8X64OffAddr# q i v s, () #)
    put 0# (broadcastInt8X64# k)
    put 1# (plusInt8X64# x y)
    put 2# (minusInt8X64# x y)
    put 3# (timesInt8X64# x y)
    put 4# (minInt8X64# x y)
    put 5# (maxInt8X64# x y)
    put 6# (andInt8X64# x y)
    put 7# (orInt8X64# x y)
    put 8# (xorInt8X64# x y)
    put 9# (negateInt8X64# x)
    put 10# (absInt8X64# x)
  check "Word8X64" $ \(W8# k) p q -> do
    let x = indexWord8X64OffAddr# p 0#
        y = indexWord8X64OffAddr# p 1#
        put i v = IO $ \s -> (# writeWord8X64OffAddr# q i v s, () #)
    put 0# (broadcastWord8X64# k)
    put 1# (plusWord8X64# x y)
    put 2# (minusWord8X64# x y)
    put 3# (timesWord8X64# x y)
    put 4# (minWord8X64# x y)
    put 5# (maxWord8X64# x y)
    put 6# (andWord8X64# x y)
    put 7# (orWord8X64# x y)
    put 8# (xorWord8X64# x y)
  check "Int16X32" $ \(I16# k) p q -> do
    let x = indexInt16X32OffAddr# p 0#
        y = indexInt16X32OffAddr# p 1#
        put i v = IO $ \s -> (# writeInt16X32OffAddr# q i v s, () #)
    put 0# (broadcastInt16X32# k)
    put 1# (plusInt16X32# x y)
    put 2# (minusInt16X32# x y)
    put 3# (timesInt16X32# x y)
    put 4# (minInt16X32# x y)
    put 5# (maxInt16X32# x y)
    put 6# (andInt16X32# x y)
    put 7# (orInt16X32# x y)
    put 8# (xorInt16X32# x y)
    put 9# (negateInt16X32# x)
    put 10# (absInt16X32# x)
  check "Word16X32" $ \(W16# k) p q -> do
    let x = indexWord16X32OffAddr# p 0#
        y = indexWord16X32OffAddr# p 1#
        put i v = IO $ \s -> (# writeWord16X32OffAddr# q i v s, () #)
    put 0# (broadcastWord16X32# k)
    put 1# (plusWord16X32# x y)
    put 2# (minusWord16X32# x y)
    put 3# (timesWord16X32# x y)
    put 4# (minWord16X32# x y)
    put 5# (maxWord16X32# x y)
    put 6# (andWord16X32# x y)
    put 7# (orWord16X32# x y)
    put 8# (xorWord16X32# x y)
  check "Int32X16" $ \(I32# k) p q -> do
    let x = indexInt32X16OffAddr# p 0#
        y = indexInt32X16OffAddr# p 1#
        put i v = IO $ \s -> (# writeInt32X16OffAddr# q i v s, () #)
    put 0# (broadcastInt32X16# k)
    put 1# (plusInt32X16# x y)
    put 2# (minusInt32X16# x y)
    put 3# (timesInt32X16# x y)
    put 4# (minInt32X16# x y)
    put 5# (maxInt32X16# x y)
    put 6# (andInt32X16# x y)
    put 7# (orInt32X16# x y)
    put 8# (xorInt32X16# x y)
    put 9# (negateInt32X16# x)
    put 10# (absInt32X16# x)
  check "Word32X16" $ \(W32# k) p q -> do
    let x = indexWord32X16OffAddr# p 0#
        y = indexWord32X16OffAddr# p 1#
        put i v = IO $ \s -> (# writeWord32X16OffAddr# q i v s, () #)
    put 0# (broadcastWord32X16# k)
    put 1# (plusWord32X16# x y)
    put 2# (minusWord32X16# x y)
    put 3# (timesWord32X16# x y)
    put 4# (minWord32X16# x y)
    put 5# (maxWord32X16# x y)
    put 6# (andWord32X16# x y)
    put 7# (orWord32X16# x y)
    put 8# (xorWord32X16# x y)
  check "Int64X8" $ \(I64# k) p q -> do
    let x = indexInt64X8OffAddr# p 0#
        y = indexInt64X8OffAddr# p 1#
        put i v = IO $ \s -> (# writeInt64X8OffAddr# q i v s, () #)
    put 0# (broadcastInt64X8# k)
    put 1# (plusInt64X8# x y)
    put 2# (minusInt64X8# x y)
    put 3# (timesInt64X8# x y)
    put 4# (minInt64X8# x y)
    put 5# (maxInt64X8# x y)
    put 6# (andInt64X8# x y)
    put 7# (orInt64X8# x y)
    put 8# (xorInt64X8# x y)
    put 9# (negateInt64X8# x)
    put 10# (absInt64X8# x)
  check "Word64X8" $ \(W64# k) p q -> do
    let x = indexWord64X8OffAddr# p 0#
        y = indexWord64X8OffAddr# p 1#
        put i v = IO $ \s -> (# writeWord64X8OffAddr# q i v s, () #)
    put 0# (broadcastWord64X8# k)
    put 1# (plusWord64X8# x y)
    put 2# (minusWord64X8# x y)
    put 3# (timesWord64X8# x y)
    put 4# (minWord64X8# x y)
    put 5# (maxWord64X8# x y)
    put 6# (andWord64X8# x y)
    put 7# (orWord64X8# x y)
    put 8# (xorWord64X8# x y)
