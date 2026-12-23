{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures #-}
module DependentRecordMultiWitnessRnFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- 1. Forward reference: witness declared after dependent field.
data BadForward = MkBadForward
  { bfVec :: Vec bfLen Int
  , bfLen :: Nat
  }

-- 2. Cyclic field references.
data BadCycle = MkBadCycle
  { bcA :: Vec bcB Int
  , bcB :: Vec bcA Int
  }
