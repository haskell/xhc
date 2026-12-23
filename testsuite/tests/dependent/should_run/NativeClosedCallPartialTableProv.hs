{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -O0 #-}
module NativeClosedCallPartialTableProv (Nat (..), accPlus (..)) where

data Nat = Zero | Succ Nat

-- At -O0 the table of accPlus has only the Zero equation.
accPlus :: Nat -> Nat -> Nat
accPlus Zero n = n
accPlus (Succ k) n = go k (Succ n)
  where
    go Zero acc = acc
    go (Succ j) acc = go j (Succ acc)
