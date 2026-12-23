{-# LANGUAGE GHC2024, DependentTypes, LinearTypes #-}
module DependentLinearRetainedViolationFail where

data Nat = Z | S Nat

dupLin :: foreach (n %1 :: Nat) -> (Nat, Nat)
dupLin n = (n, n)
