{-# LANGUAGE DependentTypes, DataKinds, GADTs, TypeOperators, ScopedTypeVariables #-}
module LocalConstructorFunction where

import Data.Proxy
import Data.Type.Equality

data Nat = Z | S Nat

size :: Nat -> Nat
size n = helper n
  where
    helper :: Nat -> Nat
    helper x = S x

-- A local function that applies a constructor reduces for an open argument.
open :: forall (n :: Nat). Proxy n -> size n :~: S n
open _ = Refl
