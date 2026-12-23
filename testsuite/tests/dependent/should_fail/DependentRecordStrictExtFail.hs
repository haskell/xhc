{-# LANGUAGE GHC2024, DependentTypes, Strict #-}
module DependentRecordStrictExtFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data SizedStrict = MkSizedStrict
  { stLen :: Nat
  , stVec :: Vec stLen Int
  }
