{-# LANGUAGE DependentTypes #-}
-- A constructor with :~: fields after foreach fields. The first Given
-- rewrites i in the second, so the pattern-match checker refutes the
-- shorter vectors.
-- See Note [Rewriting with a Given on a retained index] in GHC.Tc.Solver.Rewrite.
module IndexGivenPmcField where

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

data U where
  MkU :: foreach (i :: Nat) -> i :~: S Z -> foreach (j :: Nat) -> j :~: plus i i -> Vec Char j -> U

firstTwo :: U -> String
firstTwo (MkU _ Refl _ Refl (c :> d :> _)) = [c, d]
