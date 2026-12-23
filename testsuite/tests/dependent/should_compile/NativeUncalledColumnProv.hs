{-# LANGUAGE DependentTypes #-}
-- Functions that match on one argument other than the first. No function
-- in this module calls them, and each one still publishes its equations.
module NativeUncalledColumnProv where

data Nat = Z | S Nat

-- The third of three arguments.
pick :: Nat -> Nat -> Nat -> Nat
pick a _ Z = a
pick a b (S n) = pick a b n

-- The second of three arguments.
pickSecond :: Nat -> Nat -> Nat -> Nat
pickSecond a Z _ = a
pickSecond a (S n) b = pickSecond a n b

-- The fourth of four arguments.
pickLast :: Nat -> Nat -> Nat -> Nat -> Nat
pickLast a _ _ Z = a
pickLast a b c (S n) = pickLast a b c n
