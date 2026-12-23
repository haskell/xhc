{-# LANGUAGE DependentTypes #-}
-- Orientation of a Given on a retained index: the occurs check, and two
-- retained indices.
-- See Note [Rewriting with a Given on a retained index] in GHC.Tc.Solver.Rewrite.
module IndexGivenOrientation where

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

-- i ~ S i rewrites nothing, and the solver stops.
occurs :: foreach (i :: Nat) -> i :~: S i -> Vec Char i -> Int
occurs _ Refl _ = 0

-- i ~ j with both retained, then j ~ S Z, in both orders.
twoIndices :: foreach (i :: Nat) (j :: Nat) -> i :~: j -> j :~: S Z
           -> Vec Char (plus i i) -> Vec Char (S (S Z))
twoIndices _ _ Refl Refl v = v

twoIndicesLater :: foreach (i :: Nat) (j :: Nat) -> j :~: S Z -> i :~: j
                -> Vec Char (plus i i) -> Vec Char (S (S Z))
twoIndicesLater _ _ Refl Refl v = v
