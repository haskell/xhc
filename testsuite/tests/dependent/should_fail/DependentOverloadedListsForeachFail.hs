{-# LANGUAGE GHC2024, DependentTypes, OverloadedLists #-}
module DependentOverloadedListsForeachFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

len :: [a] -> Nat
len []       = Z
len (_ : xs) = S (len xs)

fromL :: foreach (xs :: [Int]) -> Vec (len xs) Int
fromL []       = VNil
fromL (x : xs) = VCons x (fromL xs)

badCall :: Vec (len '[1, 2]) Int
badCall = fromL [1, 2]
