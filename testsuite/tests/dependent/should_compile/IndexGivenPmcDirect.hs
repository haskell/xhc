{-# LANGUAGE DependentTypes #-}
-- The Given i ~ S Z rewrites i in plus i i, so the pattern-match checker
-- knows that the vector has two elements.
-- See Note [Rewriting with a Given on a retained index] in GHC.Tc.Solver.Rewrite.
module IndexGivenPmcDirect where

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

h :: foreach (i :: Nat) -> i :~: S Z -> Vec Char (plus i i) -> String
h _ Refl (c :> d :> _) = [c, d]
