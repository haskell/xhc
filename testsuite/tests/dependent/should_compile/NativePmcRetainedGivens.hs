{-# LANGUAGE DependentTypes, BangPatterns #-}
-- The pattern-match checker uses the constructor facts of retained Ids.
-- Each last equation can match only a bottom witness, so its right-hand
-- side is inaccessible.
module NativePmcRetainedGivens where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

add :: Nat -> Nat -> Nat
add Zero m = m
add (Succ n) m = Succ (add n m)

-- n ~ m and different constructors for m and n.
sameRows :: foreach (m n :: Nat) -> m :~: n -> Int
sameRows Zero Zero Refl = 0
sameRows (Succ _) (Succ _) Refl = 1
sameRows _ _ !_ = 2

-- add (Succ k) Zero reduces to Succ (add k Zero), which is not Zero.
addRows :: foreach (n :: Nat) -> add n Zero :~: Zero -> Int
addRows Zero Refl = 0
addRows _ !_ = 1
