{-# LANGUAGE DependentTypes #-}
module NativeUnsupportedOptionTarget where

data Nat = Z | S Nat

data Vec a (n :: Nat) where
  VNil :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

replicateVec :: forall a. foreach (n :: Nat) -> a -> Vec a n
replicateVec Z _ = VNil
replicateVec (S n) x = VCons x (replicateVec n x)
