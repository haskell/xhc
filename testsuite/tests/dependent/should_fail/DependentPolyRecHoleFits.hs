{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
module DependentPolyRecHoleFits where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

lenVec :: Vec n a -> Int
lenVec VNil         = 0
lenVec (VCons _ xs) = 1 + _dep xs

outerVec :: Vec n a -> Int
outerVec xs = go xs
  where
    go :: Vec m b -> Int
    go VNil         = 0
    go (VCons _ ys) = 1 + _dep_loc ys

lenDep :: foreach (n :: Nat) -> Vec n a -> Int
lenDep Z     VNil         = 0
lenDep (S k) (VCons _ xs) = 1 + _dep_ref xs
