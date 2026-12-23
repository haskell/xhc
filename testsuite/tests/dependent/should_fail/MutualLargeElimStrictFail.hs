{-# LANGUAGE DataKinds, DependentTypes, GADTs, Strict #-}
module MutualLargeElimStrictFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

evenStrict :: Nat -> Type
evenStrict Z     = Int
evenStrict (S n) = Maybe (oddStrict n)

oddStrict :: Nat -> Type
oddStrict Z     = Bool
oddStrict (S n) = Either Int (evenStrict n)

bad :: evenStrict Z :~: Int
bad = Refl
