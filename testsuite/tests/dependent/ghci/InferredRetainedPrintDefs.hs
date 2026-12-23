{-# LANGUAGE DependentTypes #-}
module InferredRetainedPrintDefs where

data Nat = Z | S Nat deriving Show

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

skipInferred :: forall a. foreach {m :: Nat}. foreach (n :: Nat).
                Vec a m -> Vec a n -> (Nat, Nat)
skipInferred _ _ = (m, n)

onlyInferred :: forall a. foreach {k :: Nat}. Vec a k -> Nat
onlyInferred _ = k
