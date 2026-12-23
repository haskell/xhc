{-# LANGUAGE GHC2024, DependentTypes #-}
module DependentRecordDerivingStockFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data SizedShow = MkSizedShow
  { shLen :: Nat
  , shVec :: Vec shLen Int
  } deriving stock (Show)
