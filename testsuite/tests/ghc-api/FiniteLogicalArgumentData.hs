{-# LANGUAGE DataKinds, TypeFamilies #-}
module FiniteLogicalArgumentData where

data Nat = Z | S Nat
data Pair = Pair Nat Nat

type One = 'S 'Z
type family Unknown :: Nat

cycleNat :: Nat
cycleNat = S cycleNat
