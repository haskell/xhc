{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -O1 #-}
module NativeClosedCallDependencyCodeProv (Nat (..), accPlus (..)) where

data Nat = Zero | Succ Nat

-- At -O1 GHC publishes no table for accPlus, so a call in a type runs it.
accPlus :: Nat -> Nat -> Nat
accPlus m n = go m n
  where
    go Zero acc = acc
    go (Succ k) acc = go k (Succ acc)
