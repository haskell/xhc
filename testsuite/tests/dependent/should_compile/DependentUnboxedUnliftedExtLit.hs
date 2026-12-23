{-# LANGUAGE GHC2024, DependentTypes, TypeFamilies, UnboxedTuples, UnboxedSums,
             MagicHash, UnliftedDatatypes, UnliftedNewtypes, ExtendedLiterals,
             NoListTuplePuns #-}
module DependentUnboxedUnliftedExtLit where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (Int#, Int8#, Word#, Word16#, UnliftedType, TYPE, RuntimeRep(IntRep))
import GHC.Types (Sum2#)

data LevEq :: forall {r} (a :: TYPE r). a -> a -> Type where
  LevRefl :: forall {r} {a :: TYPE r} {x :: a}. LevEq x x

type family FstU (p :: (# Int#, Word# #)) :: Int# where
  FstU (# x, _ #) = x

type family FromSum (s :: Sum2# Int# Word#) :: Int# where
  FromSum (# x | #) = x
  FromSum (# | _ #) = 0#

data UNat :: UnliftedType where
  UZ :: UNat
  US :: UNat -> UNat

type family UPred (n :: UNat) :: UNat where
  UPred UZ     = UZ
  UPred (US n) = n

newtype UWrap :: TYPE IntRep where
  MkUWrap :: Int# -> UWrap

type family UnUWrap (w :: UWrap) :: Int# where
  UnUWrap (MkUWrap x) = x

type family IdI8 (x :: Int8#) :: Int8# where
  IdI8 x = x

type family IdW16 (x :: Word16#) :: Word16# where
  IdW16 x = x

proofTup :: LevEq (FstU (# 3#, 4## #)) 3#
proofTup = LevRefl

proofSum :: LevEq (FromSum (# 3# | #)) 3#
proofSum = LevRefl

proofUNat :: LevEq (UPred (US UZ)) UZ
proofUNat = LevRefl

proofUWrap :: LevEq (UnUWrap (MkUWrap 7#)) 7#
proofUWrap = LevRefl

proofI8 :: LevEq (IdI8 42#Int8) 42#Int8
proofI8 = LevRefl

proofW16 :: LevEq (IdW16 12#Word16) 12#Word16
proofW16 = LevRefl

proofList :: [True, False] :~: (True : False : [])
proofList = Refl
