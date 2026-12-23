{-# LANGUAGE GHC2024, DependentTypes, PartialTypeSignatures, NamedWildCards #-}
module DependentPartialSigForeachFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

bad1 :: foreach (n :: Nat) -> Vec n _ -> _
bad1 n _ = n

bad2 :: foreach (n :: _k) -> Int
bad2 _ = 0
