{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures, PolyKinds,
             RankNTypes, TypeOperators, UnsaturatedTypeFamilies #-}
module RetainedConResultIndexBad where

import Data.Kind (Type)
import GHC.Types (Matchability(Unmatchable))

type U = Unmatchable

data Nat = Zero | Succ Nat

-- Function-valued retained field cannot appear in a result argument.
data BadFunResult (f :: Bool %U -> Bool) :: Type where
  MkBadFun :: foreach (f :: Bool -> Bool) -> BadFunResult f

-- Polytype cannot appear in an erased result argument of a retained constructor.
data BadPolyResult (t :: Type) (n :: Nat) :: Type where
  MkBadPoly :: foreach (n :: Nat) -> BadPolyResult (forall a. a -> a) n
