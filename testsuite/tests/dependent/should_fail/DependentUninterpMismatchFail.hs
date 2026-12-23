{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Check that distinct uncertified functions in retained arguments do not unify
-- and do not spuriously reduce.
module DependentUninterpMismatchFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vreplicate :: foreach (n :: Nat) -> a -> Vec n a
vreplicate Z     _ = VNil
vreplicate (S m) x = x :> vreplicate m x

fromIntA :: Int -> Nat
fromIntA 0 = Z
fromIntA k = S (fromIntA (k - 1))

fromIntB :: Int -> Nat
fromIntB 0 = Z
fromIntB k = S (fromIntB (k - 1))

-- Two distinct uncertified calls must not match.
badDistinct :: foreach (k :: Int) -> Vec (fromIntA k) Char
badDistinct k = vreplicate (fromIntB k) 'x'

-- An uncertified call must not reduce to a constructor.
badReduce :: foreach (k :: Int) -> Vec Z Char
badReduce k = vreplicate (fromIntA k) 'x'
