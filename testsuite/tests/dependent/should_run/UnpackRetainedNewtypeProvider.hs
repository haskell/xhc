{-# LANGUAGE DependentTypes, MagicHash, UnboxedTuples #-}
module UnpackRetainedNewtypeProvider
  ( Utf8Text, makeText, inspectText
  , Packed(Packed), Boxed(Boxed), packedSample, boxedSample
  ) where

import GHC.Exts
  ( ByteArray#, Int(I#), Int#, newByteArray#, runRW#, setByteArray#
  , sizeofByteArray#, unsafeFreezeByteArray#
  )
import GHC.TypeNats (Nat)

-- The two offsets and the backing array have fixed worker types.
type role ByteSlice nominal
data ByteSlice (n :: Nat) = ByteSlice Int# Int# ByteArray#
newtype Utf8Text (n :: Nat) = Utf8Text (ByteSlice n)

makeText :: foreach (n :: Nat) -> Utf8Text n
makeText n = case (fromIntegral n :: Int, fromIntegral n + 2 :: Int) of
  (I# len, I# size) -> runRW# $ \s0 -> case newByteArray# size s0 of
    (# s1, buffer #) -> case setByteArray# buffer 0# size 0# s1 of
      s2 -> case unsafeFreezeByteArray# buffer s2 of
        (# _, bytes #) -> Utf8Text (ByteSlice 1# len bytes)

{-# NOINLINE inspectText #-}
inspectText :: foreach (n :: Nat) -> Utf8Text n -> (Nat, Int, Int, Int)
inspectText n (Utf8Text (ByteSlice off len bytes)) = (n, I# off, I# len, I# (sizeofByteArray# bytes))

data Packed where
  Packed :: foreach (n :: Nat) -> {-# UNPACK #-} !(Utf8Text n) -> Bool -> Packed

data Boxed where
  Boxed :: foreach (n :: Nat) -> {-# NOUNPACK #-} !(Utf8Text n) -> Bool -> Boxed

{-# NOINLINE packedSample #-}
packedSample :: Packed
packedSample = Packed 3 (makeText 3) (error "lazy field")

{-# NOINLINE boxedSample #-}
boxedSample :: Boxed
boxedSample = Boxed 3 (makeText 3) (error "lazy field")
