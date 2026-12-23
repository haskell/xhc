{-# LANGUAGE DependentTypes, ExtendedLiterals, GADTs, MagicHash, PolyKinds, StandaloneKindSignatures, TypeFamilies, TypeOperators #-}

-- | Test sized primitive type literals (Int8#..Word64#): kinds, wrapping,
-- type equality, type families, GADTs, open-type readback, and cross-module
-- interface round-trip.
module SizedPrimTyLit where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts
  ( RuntimeRep, TYPE
  , Int8#, Int16#, Int32#, Int64#
  , Word8#, Word16#, Word32#, Word64# )
import SizedPrimTyLitProv

type EqU :: forall (r :: RuntimeRep) (k :: TYPE r). k -> k -> Type
data EqU a b where
  ReflU :: forall {r :: RuntimeRep} {k :: TYPE r} {a :: k}. EqU a a

-- Positive, negative, and boundary equality proofs across .hi aliases.
eqI8 :: 128#Int8 `EqU` I8Alias
eqI8 = ReflU

eqI8WrapZero :: 256#Int8 `EqU` 0#Int8
eqI8WrapZero = ReflU

eqW8 :: 255#Word8 `EqU` W8Alias
eqW8 = ReflU

eqW8Wrap :: 256#Word8 `EqU` 0#Word8
eqW8Wrap = ReflU

eqW8NegWrap :: -1#Word8 `EqU` 255#Word8
eqW8NegWrap = ReflU

eqI16Wrap :: 32768#Int16 `EqU` I16Alias
eqI16Wrap = ReflU

eqW16Wrap :: 65536#Word16 `EqU` 0#Word16
eqW16Wrap = ReflU

eqW16NegWrap :: -1#Word16 `EqU` W16Alias
eqW16NegWrap = ReflU

eqI32Wrap :: 2147483648#Int32 `EqU` I32Alias
eqI32Wrap = ReflU

eqW32Wrap :: 4294967296#Word32 `EqU` 0#Word32
eqW32Wrap = ReflU

eqW32NegWrap :: -1#Word32 `EqU` W32Alias
eqW32NegWrap = ReflU

eqI64Wrap :: 9223372036854775808#Int64 `EqU` I64Alias
eqI64Wrap = ReflU

eqW64Wrap :: 18446744073709551616#Word64 `EqU` 0#Word64
eqW64Wrap = ReflU

eqW64NegWrap :: -1#Word64 `EqU` W64Alias
eqW64NegWrap = ReflU

-- Cross-module type families verify both matching and apartness.
famI8True :: IsZeroI8 0#Int8 :~: True
famI8True = Refl

famI8WrapTrue :: IsZeroI8 256#Int8 :~: True
famI8WrapTrue = Refl

famI8False :: IsZeroI8 1#Int8 :~: False
famI8False = Refl

famW8True :: IsZeroW8 256#Word8 :~: True
famW8True = Refl

famW8False :: IsZeroW8 1#Word8 :~: False
famW8False = Refl

famI16True :: IsMaxI16 32767#Int16 :~: True
famI16True = Refl

famI16False :: IsMaxI16 -32768#Int16 :~: False
famI16False = Refl

famW16True :: IsMaxW16 -1#Word16 :~: True
famW16True = Refl

famI32True :: IsMinI32 2147483648#Int32 :~: True
famI32True = Refl

famW32True :: IsMaxW32 -1#Word32 :~: True
famW32True = Refl

famI64True :: IsMinI64 9223372036854775808#Int64 :~: True
famI64True = Refl

famW64True :: IsMaxW64 -1#Word64 :~: True
famW64True = Refl

-- Open-type evaluation readback for all eight sized primitive kinds.
openI8  :: forall (b :: Bool). constI8  b `EqU` I8Alias
openI8  = ReflU
openI16 :: forall (b :: Bool). constI16 b `EqU` I16Alias
openI16 = ReflU
openI32 :: forall (b :: Bool). constI32 b `EqU` I32Alias
openI32 = ReflU
openI64 :: forall (b :: Bool). constI64 b `EqU` I64Alias
openI64 = ReflU
openW8  :: forall (b :: Bool). constW8  b `EqU` W8Alias
openW8  = ReflU
openW16 :: forall (b :: Bool). constW16 b `EqU` W16Alias
openW16 = ReflU
openW32 :: forall (b :: Bool). constW32 b `EqU` W32Alias
openW32 = ReflU
openW64 :: forall (b :: Bool). constW64 b `EqU` W64Alias
openW64 = ReflU

-- Cross-module functions and GADTs using sized primitive type literals.
useWrappers :: (ProxyI8 -128#Int8, ProxyW8 0#Word8, TagI8 -1#Int8)
useWrappers = (wrapI8 ProxyI8, wrapW8 ProxyW8, mkTagI8)

matchTags :: TagI8 256#Int8 -> TagW64 -1#Word64 -> Bool
matchTags TagZeroI8 TagMaxW64 = True
matchTags _         _         = False
