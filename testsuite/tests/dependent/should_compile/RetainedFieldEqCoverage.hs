{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wincomplete-patterns #-}
-- The coverage checker uses the equalities after a retained field. On
-- Cmp Z Z only EQNat is possible, so onlyEq needs no other equation.
-- On Cmp m n every constructor is possible, so missing gets a warning.
module RetainedFieldEqCoverage where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n
  EQNat :: (n ~ m) => Cmp m n
  GTNat :: foreach (z :: Nat) -> (m ~ plus n (S z)) => Cmp m n

onlyEq :: Cmp Z Z -> Int
onlyEq EQNat = 0

onlyLt :: Cmp Z (S Z) -> Int
onlyLt (LTNat _) = 1

missing :: Cmp m n -> Int
missing EQNat = 0
