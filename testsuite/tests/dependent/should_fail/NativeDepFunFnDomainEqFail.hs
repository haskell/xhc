{-# LANGUAGE DataKinds, DependentTypes, PolyKinds, TypeFamilies #-}
module NativeDepFunFnDomainEqFail where

import Data.Coerce (coerce)
import Data.Kind (Type)

data Nat = Z | S Nat
newtype WrapNat = WrapNat Nat

type family Id (a :: Type) :: Type where
  Id a = a

data Proxy' (x :: k) = MkProxy'

-- Non-equal result domains must still be rejected.
badResult :: (foreach (g :: Nat -> Id Bool) -> Proxy' g -> Int)
          -> (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)
badResult h = h

-- Non-equal argument domains must still be rejected.
badArg :: (foreach (g :: Bool -> Id Nat) -> Proxy' g -> Int)
       -> (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)
badArg h = h

-- Representational-only newtype domains must be rejected (domain conversion is nominal).
badNewtypeNom :: (foreach (g :: Nat -> WrapNat) -> Proxy' g -> Int)
              -> (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)
badNewtypeNom h = h

-- Even under Coercible (representational role), DepFunCo domains stay nominal.
badNewtypeRepr :: (foreach (g :: Nat -> WrapNat) -> Proxy' g -> Int)
               -> (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)
badNewtypeRepr h = coerce h
