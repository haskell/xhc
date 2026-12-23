{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
module MutualLargeElimNonExhaustiveFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

evenMiss :: Nat -> Type
evenMiss Z     = Int
evenMiss (S n) = Maybe (oddMiss n)

oddMiss :: Nat -> Type
oddMiss (S n) = Either Int (evenMiss n)

bad :: evenMiss Z :~: Int
bad = Refl
