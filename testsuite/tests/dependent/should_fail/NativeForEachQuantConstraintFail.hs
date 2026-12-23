{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
module NativeForEachQuantConstraintFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

class NoInst a b where
  noInst :: a -> b -> Int

useNoInst :: foreach (n :: Nat) -> (forall a. NoInst a (Vec n a)) => Vec n Int -> Int
useNoInst _ v = noInst (1 :: Int) v

-- 1. Missing instance at call site.
missingInstCall :: Int
missingInstCall = useNoInst Z VNil

-- 2. Wrong retained index: Given quantifies over m, Wanted needs n.
wrongIndex :: foreach (n :: Nat) -> foreach (m :: Nat) -> (forall a. NoInst a (Vec m a)) => Vec n Int -> Int
wrongIndex _ _ v = noInst (1 :: Int) v
