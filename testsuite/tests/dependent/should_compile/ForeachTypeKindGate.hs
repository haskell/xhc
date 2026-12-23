{-# LANGUAGE DependentTypes, StarIsType, UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-star-is-type #-}

-- Type-kinded visible foreach functions must not enter the early source-table
-- batch even when the kind is written via a local synonym, *, ★, or TYPE.
module ForeachTypeKindGate where

import Data.Kind (Type)
import GHC.Exts (LiftedRep, TYPE)

data Nat = Zero | Succ Nat

data Vec (n :: Nat) a where
  Nil  :: Vec Zero a
  Cons :: a -> Vec n a -> Vec (Succ n) a

type K = Type
type KStar = *
type KTYPE = TYPE LiftedRep

describeK :: foreach (a :: K) -> String
describeK a = case a of
  Vec Zero Int -> "vz"
  _ -> "other"

describeStar :: foreach (a :: *) -> String
describeStar a = case a of
  Vec Zero Int -> "vz"
  _ -> "other"

describeUnicodeStar :: foreach (a :: ★) -> String
describeUnicodeStar a = case a of
  Vec Zero Int -> "vz"
  _ -> "other"

describeKStar :: foreach (a :: KStar) -> String
describeKStar a = case a of
  Vec Zero Int -> "vz"
  _ -> "other"

describeTYPE :: foreach (a :: TYPE LiftedRep) -> String
describeTYPE a = case a of
  Vec Zero Int -> "vz"
  _ -> "other"

describeKTYPE :: foreach (a :: KTYPE) -> String
describeKTYPE a = case a of
  Vec Zero Int -> "vz"
  _ -> "other"

useK :: String
useK = describeK (type (Vec Zero Int))

useStar :: String
useStar = describeStar (type (Vec Zero Int))

useUnicodeStar :: String
useUnicodeStar = describeUnicodeStar (type (Vec Zero Int))

useKStar :: String
useKStar = describeKStar (type (Vec Zero Int))

useTYPE :: String
useTYPE = describeTYPE (type (Vec Zero Int))

useKTYPE :: String
useKTYPE = describeKTYPE (type (Vec Zero Int))
