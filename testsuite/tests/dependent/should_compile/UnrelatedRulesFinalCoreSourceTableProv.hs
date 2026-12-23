{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}

-- Check that an unrelated RULES pragma in a retained module does not
-- withdraw FinalCoreSourceTable equations for other bindings at -O0 or
-- under -fno-code -fwrite-interface.
module UnrelatedRulesFinalCoreSourceTableProv
  ( Nat (..), plus (..), Vec (..), appendVec (..), replicateVec, helper
  ) where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data Vec a (n :: Nat) where
  VNil :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

appendVec :: Vec a n -> Vec a m -> Vec a (plus n m)
appendVec VNil ys = ys
appendVec (VCons x xs) ys = VCons x (appendVec xs ys)

replicateVec :: forall a. foreach (n :: Nat) -> a -> Vec a n
replicateVec Z _ = VNil
replicateVec (S n) x = VCons x (replicateVec n x)

{-# NOINLINE helper #-}
helper :: Int -> Int
helper x = x + 1

{-# RULES "negate/helper" forall x. negate (helper x) = negate x - 1 #-}
