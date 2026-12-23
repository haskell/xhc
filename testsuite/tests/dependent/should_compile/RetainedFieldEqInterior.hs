{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wincomplete-patterns #-}
-- Equality contexts between retained fields. Each context scopes over the
-- later fields, so a later field pattern can use it. The coverage checker
-- uses it too: each function below is exhaustive.
module RetainedFieldEqInterior where

import Data.Kind (Type)

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data Vec (a :: Type) (n :: Nat) where
  VNil :: Vec a Z
  (:>) :: a -> Vec a n -> Vec a (S n)
infixr 5 :>

-- The context between the fields refines m for the vector field.
data T (a :: Type) (m :: Nat) where
  MkT :: foreach (n :: Nat) -> (m ~ S n) => Vec a m -> T a m

headT :: T a m -> a
headT (MkT _ (x :> _)) = x

-- Two contexts at different positions. The second mentions both fields.
data U where
  MkU :: foreach (i :: Nat) -> (i ~ S Z) => foreach (j :: Nat) -> (j ~ S (S i))
      => Vec Char j -> U

firstTwo :: U -> String
firstTwo (MkU _ _ (c :> d :> _)) = [c, d]

mkU :: U
mkU = MkU (S Z) (S (S (S Z))) ('a' :> 'b' :> 'c' :> VNil)

mkT :: T Char (S (S Z))
mkT = MkT (S Z) ('x' :> 'y' :> VNil)
