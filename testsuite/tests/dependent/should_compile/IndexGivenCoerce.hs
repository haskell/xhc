{-# LANGUAGE DependentTypes #-}
-- The Given i ~ S Z rewrites the Given plus i i ~ j, so j ~ S (S Z).
-- See Note [Rewriting with a Given on a retained index] in GHC.Tc.Solver.Rewrite.
module IndexGivenCoerce where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data Vec (a :: Type) (n :: Nat) where
  VNil :: Vec a Z
  (:>) :: a -> Vec a n -> Vec a (S n)
infixr 5 :>

h :: foreach (i :: Nat) -> i :~: S Z -> foreach (j :: Nat) -> j :~: plus i i
  -> Vec Char j -> Vec Char (S (S Z))
h _ Refl _ Refl v = v
