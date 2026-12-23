{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures #-}
module DependentRecordMultiWitnessStrictFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- Strict bang on a non-first witness field.
data BadStrictNonFirst = MkBadStrictNonFirst
  { bsTag :: Bool
  , bsLen :: !Nat
  , bsVec :: Vec bsLen Int
  }
