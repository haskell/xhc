{-# LANGUAGE DependentTypes #-}
module NativeClosedRuleNat (Nat (..), One) where

data Nat = Zero | Succ Nat

type One = Succ Zero
