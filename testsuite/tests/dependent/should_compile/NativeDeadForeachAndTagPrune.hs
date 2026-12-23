{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}

module NativeDeadForeachAndTagPrune
  ( Nat(..)
  , Vec(..)
  , RVec(..)
  , headVecDep
  , loopDeadIdx
  , loopGrow
  , loopRetainedVec
  , tailSumDep
  ) where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a 'Z
  VCons :: a -> Vec a n -> Vec a ('S n)

data RVec (a :: Type) (n :: Nat) where
  RVNil  :: RVec a 'Z
  RVCons :: foreach (m :: Nat) -> a -> RVec a m -> RVec a ('S m)

{-# NOINLINE headVecDep #-}
headVecDep :: forall a. foreach (n :: Nat) -> Vec a ('S n) -> a
headVecDep _ (VCons x _) = x

{-# NOINLINE loopDeadIdx #-}
loopDeadIdx :: foreach (n :: Nat) -> Vec Int n -> Int -> Int
loopDeadIdx n v k
  | k <= 0    = 0
  | otherwise = 1 + loopDeadIdx n v (k - 1)

{-# NOINLINE loopGrow #-}
loopGrow :: foreach (n :: Nat) -> Vec Int n -> Int -> Int
loopGrow n v k
  | k <= 0    = case v of
                  VNil      -> 0
                  VCons x _ -> x
  | otherwise = loopGrow (S n) (VCons k v) (k - 1)

{-# NOINLINE loopRetainedVec #-}
loopRetainedVec :: foreach (n :: Nat) -> RVec Int n -> Int -> Int
loopRetainedVec _ RVNil           acc = acc
loopRetainedVec _ (RVCons k x xs) acc = loopRetainedVec k xs (acc + x)

sumVec :: foreach (n :: Nat) -> Vec Int n -> Int
sumVec Z     VNil         = 0
sumVec (S k) (VCons x xs) = x + sumVec k xs

{-# NOINLINE tailSumDep #-}
tailSumDep :: foreach (n :: Nat) -> Vec Int n -> Int
tailSumDep _ VNil         = 0
tailSumDep n (VCons x xs) = case n of
  S k -> x + sumVec k xs
