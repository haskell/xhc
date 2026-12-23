{-# LANGUAGE DependentTypes #-}
-- Givens that make two retained indices equal to the same constructor prove
-- that the indices are equal. See Note [Paths through a constructor] in
-- GHC.Tc.Solver.Irred.
module NativeIndexPathThroughCon where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

-- Two retained indices equal to the same constructor are equal.
both :: foreach (x :: Nat) -> foreach (y :: Nat) -> x :~: S Z -> y :~: S Z -> Proxy x -> Proxy y
both _ _ Refl Refl p = p

-- The constructor can have fields.
fields :: foreach (k :: Nat) -> foreach (x :: Nat) -> foreach (y :: Nat)
       -> x :~: S k -> y :~: S k -> Proxy x -> Proxy y
fields _ _ _ Refl Refl p = p
