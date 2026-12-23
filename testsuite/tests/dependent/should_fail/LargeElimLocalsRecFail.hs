{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables #-}
module LargeElimLocalsRecFail where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

rigid :: forall (n :: Nat). Proxy n -> Int
rigid _ = case (Refl :: go (S n) :~: Int) of
  Refl -> 0
  where
    go :: Nat -> Type
    go Z = Int
    go (S m) = go m

nondecreasing :: Int
nondecreasing = case (Refl :: go (S Z) :~: Int) of
  Refl -> 0
  where
    go :: Nat -> Type
    go Z = Int
    go (S m) = go (S m)

captured :: Bool -> Int
captured b = case (Refl :: go (S Z) :~: Int) of
  Refl -> 0
  where
    go :: Nat -> Type
    go Z = if b then type Int else type Bool
    go (S m) = go m
