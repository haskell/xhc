{-# LANGUAGE DependentTypes, GADTs, DataKinds #-}
-- Provider module for -fwrite-if-simplified-core tests on native dependent Core.
module NativeSimplifiedCoreProv
  ( Nat(..)
  , Vec(..)
  , add
  , replicateVec
  , vecSum
  , vecToList
  , refineCall
  , refineSourceCall
  , Packed(..)
  , packVec
  , unpackSum
  ) where

data Nat = Z | S Nat deriving (Eq, Show)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

privAdd :: Nat -> Nat -> Nat
privAdd Z m = m
privAdd (S n) m = S (privAdd n m)

add :: Nat -> Nat -> Nat
add n m = privAdd n m

replicateVec :: forall a. foreach (n :: Nat) -> a -> Vec a n
replicateVec Z _ = VNil
replicateVec (S n) x = VCons x (replicateVec n x)

vecSum :: forall (n :: Nat). Vec Int n -> Int
vecSum VNil = 0
vecSum (VCons x xs) = x + vecSum xs

vecToList :: forall (n :: Nat) a. Vec a n -> [a]
vecToList VNil = []
vecToList (VCons x xs) = x : vecToList xs

refineCall :: foreach (f :: Nat -> Nat) -> foreach (n :: Nat) -> Vec Int (f n)
refineCall f n = case f n of
  Z   -> VNil
  S k -> VCons 2 (replicateVec k 2)

refineSourceCall :: foreach (n :: Nat) -> foreach (m :: Nat) -> Vec Int (add n m)
refineSourceCall n m = case add n m of
  Z   -> VNil
  S k -> VCons 33 (replicateVec k 33)

data Packed a where
  MkPacked :: foreach (n :: Nat) -> Vec a n -> Packed a

packVec :: foreach (n :: Nat) -> a -> Packed a
packVec n x = MkPacked n (replicateVec n x)

unpackSum :: Packed Int -> Int
unpackSum (MkPacked _ v) = vecSum v
