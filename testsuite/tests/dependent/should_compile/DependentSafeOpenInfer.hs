{-# LANGUAGE GHC2024, NoGeneralizedNewtypeDeriving, DependentTypes #-}
module DependentSafeOpenInfer where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

vlen :: foreach (n :: Nat) -> Vec n a -> Nat
vlen Z     VNil         = Z
vlen (S m) (VCons _ xs) = S (vlen m xs)

proof :: plus (S Z) n :~: S n
proof = Refl
