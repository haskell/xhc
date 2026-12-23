{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
module MutualLargeElimHiddenSynFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

type S2 :: Nat -> Type
type S2 n = oddSyn (S n)

type S1 :: Nat -> Type
type S1 n = S2 n

evenSyn :: Nat -> Type
evenSyn Z     = Int
evenSyn (S n) = S1 n

oddSyn :: Nat -> Type
oddSyn Z     = Bool
oddSyn (S n) = evenSyn (S n)

bad :: evenSyn Z :~: Int
bad = Refl
