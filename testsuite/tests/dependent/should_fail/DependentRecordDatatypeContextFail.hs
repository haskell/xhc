{-# LANGUAGE GHC2024, DependentTypes, DatatypeContexts #-}
{-# OPTIONS_GHC -Wno-deprecated-flags #-}
module DependentRecordDatatypeContextFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Show a => SizedCtx a = MkSizedCtx
  { cLen :: Nat
  , cVec :: Vec cLen a
  }
