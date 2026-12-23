{-# LANGUAGE DependentTypes, ExtendedLiterals, MagicHash, MultiParamTypeClasses, UnboxedTuples #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

-- Pure wired-in Ids, array-length primops, and literal-guarded division,
-- remainder, shift, and chr# primop applications must be verified total.
module TotalityPrimOps where

import Data.Coerce (coerce)
import GHC.Exts
import GHC.Magic (noinline)

newtype Wrap = MkWrap Int

{-# TOTAL useRealWorld #-}
useRealWorld :: Int
useRealWorld = case (\s -> (# s, 1# #)) realWorld# of (# _, i #) -> I# i

-- Two matching INCOHERENT instances make GHC mark the dictionary
-- non-canonical and wrap the call in the wired-in 'nospec' Id.
class Incoh a b where
  incohVal :: a -> b -> Int

instance {-# INCOHERENT #-} Incoh a Int where
  incohVal _ y = y

instance {-# INCOHERENT #-} Incoh Int b where
  incohVal x _ = x

{-# NOINLINE polyIncoh #-}
polyIncoh :: Incoh a b => a -> b -> Int
polyIncoh = incohVal

{-# TOTAL useNospec #-}
useNospec :: Int -> Int -> Int
useNospec x y = polyIncoh x y

{-# TOTAL useLazy #-}
useLazy :: Int -> Int
useLazy x = lazy x

{-# TOTAL useNoinline #-}
useNoinline :: Int -> Int
useNoinline x = noinline x

{-# TOTAL useOneShot #-}
useOneShot :: (Int -> Int) -> Int -> Int
useOneShot f = oneShot f

{-# TOTAL useVoid #-}
useVoid :: Int
useVoid = case void# of (# #) -> 0

{-# TOTAL useProxy #-}
useProxy :: Int
useProxy = case proxy# @Int of _ -> 0

{-# TOTAL useNullAddr #-}
useNullAddr :: () -> Addr#
useNullAddr () = nullAddr#

{-# TOTAL useSeq #-}
useSeq :: Int -> Int -> Int
useSeq x y = seq x y

{-# TOTAL useCoerce #-}
useCoerce :: Wrap -> Int
useCoerce = coerce

{-# TOTAL lenArr #-}
lenArr :: Array# a -> Int
lenArr a = I# (sizeofArray# a)

{-# TOTAL lenMutArr #-}
lenMutArr :: MutableArray# s a -> Int
lenMutArr a = I# (sizeofMutableArray# a)

{-# TOTAL lenSmallArr #-}
lenSmallArr :: SmallArray# a -> Int
lenSmallArr a = I# (sizeofSmallArray# a)

{-# TOTAL lenSmallMutArr #-}
lenSmallMutArr :: SmallMutableArray# s a -> Int
lenSmallMutArr a = I# (sizeofSmallMutableArray# a)

{-# TOTAL getLenSmallMutArr #-}
getLenSmallMutArr :: SmallMutableArray# s a -> State# s -> (# State# s, Int# #)
getLenSmallMutArr = getSizeofSmallMutableArray#

{-# TOTAL lenByteArr #-}
lenByteArr :: ByteArray# -> Int
lenByteArr a = I# (sizeofByteArray# a)

{-# TOTAL lenMutByteArr #-}
lenMutByteArr :: MutableByteArray# s -> Int
lenMutByteArr a = I# (sizeofMutableByteArray# a)

{-# TOTAL getLenMutByteArr #-}
getLenMutByteArr :: MutableByteArray# s -> State# s -> (# State# s, Int# #)
getLenMutByteArr = getSizeofMutableByteArray#

{-# TOTAL qIntPos #-}
qIntPos :: Int -> Int
qIntPos (I# n) = I# (quotInt# n 8#)

{-# TOTAL qIntNeg #-}
qIntNeg :: Int -> Int
qIntNeg (I# n) = I# (quotInt# n (-2#))

{-# TOTAL rIntPos #-}
rIntPos :: Int -> Int
rIntPos (I# n) = I# (remInt# n 64#)

{-# TOTAL qrIntPos #-}
qrIntPos :: Int -> (Int, Int)
qrIntPos (I# n) = case quotRemInt# n 2# of (# q, r #) -> (I# q, I# r)

{-# TOTAL qWordOne #-}
qWordOne :: Word -> Word
qWordOne (W# w) = W# (quotWord# w 1##)

{-# TOTAL rWordPos #-}
rWordPos :: Word -> Word
rWordPos (W# w) = W# (remWord# w 8##)

{-# TOTAL qrWordPos #-}
qrWordPos :: Word -> (Word, Word)
qrWordPos (W# w) = case quotRemWord# w 4## of (# q, r #) -> (W# q, W# r)

{-# TOTAL qInt8Pos #-}
qInt8Pos :: Int8# -> Int8#
qInt8Pos n = quotInt8# n 3#Int8

{-# TOTAL qWord8One #-}
qWord8One :: Word8# -> Word8#
qWord8One w = quotWord8# w 1#Word8

{-# TOTAL shlWordZero #-}
shlWordZero :: Word -> Word
shlWordZero (W# w) = W# (uncheckedShiftL# w 0#)

{-# TOTAL shlWord31 #-}
shlWord31 :: Word -> Word
shlWord31 (W# w) = W# (uncheckedShiftL# w 31#)

{-# TOTAL sraInt3 #-}
sraInt3 :: Int -> Int
sraInt3 (I# n) = I# (uncheckedIShiftRA# n 3#)

{-# TOTAL srlInt5 #-}
srlInt5 :: Int -> Int
srlInt5 (I# n) = I# (uncheckedIShiftRL# n 5#)

{-# TOTAL shlWord8Max #-}
shlWord8Max :: Word8# -> Word8#
shlWord8Max w = uncheckedShiftLWord8# w 7#

{-# TOTAL shlWord64Max #-}
shlWord64Max :: Word64# -> Word64#
shlWord64Max w = uncheckedShiftL64# w 63#

{-# TOTAL chrZero #-}
chrZero :: Char
chrZero = C# (chr# 0#)

{-# TOTAL chrA #-}
chrA :: Char
chrA = C# (chr# 65#)

{-# TOTAL chrMax #-}
chrMax :: Char
chrMax = C# (chr# 0x10FFFF#)
