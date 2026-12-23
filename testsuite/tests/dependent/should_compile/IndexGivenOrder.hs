{-# LANGUAGE DependentTypes #-}
-- The Givens plus i i ~ j and i ~ S Z give j ~ S (S Z) in both orders. The
-- Given on i kicks out the inert constraints that mention i.
-- See Note [Rewriting with a Given on a retained index] in GHC.Tc.Solver.Rewrite.
module IndexGivenOrder where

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

indexFirst :: foreach (i :: Nat) (j :: Nat) -> i :~: S Z -> j :~: plus i i
           -> Vec Char j -> Vec Char (S (S Z))
indexFirst _ _ Refl Refl v = v

indexLast :: foreach (i :: Nat) (j :: Nat) -> j :~: plus i i -> i :~: S Z
          -> Vec Char j -> Vec Char (S (S Z))
indexLast _ _ Refl Refl v = v

-- A stuck call on the right side of the Given on i.
stuckRight :: foreach (i :: Nat) (k :: Nat) -> i :~: plus k k -> Vec Char i -> Vec Char (plus k k)
stuckRight _ _ Refl v = v

stuckRightLater :: foreach (i :: Nat) (k :: Nat) -> i :~: plus k k -> k :~: S Z
                -> Vec Char i -> Vec Char (S (S Z))
stuckRightLater _ _ Refl Refl v = v
