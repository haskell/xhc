{-# LANGUAGE DependentTypes, GADTs, MagicHash, PolyKinds, TypeFamilies #-}
{-# LANGUAGE UnboxedSums, UnboxedTuples, UnliftedDatatypes, UnliftedNewtypes #-}
module RoadmapInferPromotedUnboxedKinds where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (Int#, RuntimeRep(IntRep), TYPE, UnliftedType)

type family First x where
  First (# a, b #) = a

tupleProof :: First (# Bool, Int #) :~: Bool
tupleProof = Refl

type family LeftType x where
  LeftType (# a | b #) = a

sumProof :: LeftType (# Char | Int #) :~: Char
sumProof = Refl

newtype UBox :: TYPE IntRep where
  UBox :: Int# -> UBox

type family Unbox x where
  Unbox ('UBox n) = n

type family IsThree (n :: Int#) :: Bool where
  IsThree 3# = True

newtypeProof :: IsThree (Unbox ('UBox 3#)) :~: True
newtypeProof = Refl

data UNat :: UnliftedType where
  UZero :: UNat
  USucc :: UNat -> UNat

type family Pred x where
  Pred (USucc n) = n

type family IsZero (n :: UNat) :: Bool where
  IsZero UZero = True

datatypeProof :: IsZero (Pred (USucc UZero)) :~: True
datatypeProof = Refl

type family Identity x where
  Identity x = x

polykindProof :: Identity True :~: True
polykindProof = Refl
