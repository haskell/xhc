{-# LANGUAGE DependentTypes, GADTs, DataKinds #-}
-- Scoped class-selector Core definitions for profiling and source-note tests.
module NativeDependentProfScoped
  ( runScopedProf
  ) where

data Nat = Z | S Nat deriving (Eq, Show)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

replicateVec :: forall a. foreach (n :: Nat) -> a -> Vec a n
replicateVec Z _ = VNil
replicateVec (S n) x = VCons x (replicateVec n x)

vecSum :: forall (n :: Nat). Vec Int n -> Int
vecSum VNil = 0
vecSum (VCons x xs) = x + vecSum xs

class Tag a where
  tagOf :: a -> Nat

instance Tag Bool where
  tagOf False = Z
  tagOf True  = S (S Z)

useOverloaded :: forall a. Tag a => a -> Int
useOverloaded x =
  {-# SCC "scoped_body" #-}
  vecSum (replicateVec (tagOf x) 9)
{-# NOINLINE useOverloaded #-}

runScopedProf :: (Int, Int)
runScopedProf = (useOverloaded False, useOverloaded True)
