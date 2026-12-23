{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

replicateVec :: foreach (n :: Nat) -> forall a. a -> Vec n a
replicateVec Z     _ = VNil
replicateVec (S n) x = VCons x (replicateVec n x)

vecToList :: Vec n a -> [a]
vecToList VNil        = []
vecToList (VCons x v) = x : vecToList v

data D where
  MkD :: foreach (n :: Nat) -> (forall a. a -> Vec n a) -> D

useD :: D -> ([Int], [Char])
useD (MkD _ gen) = (vecToList (gen (3 :: Int)), vecToList (gen 'x'))

main :: IO ()
main = do
  print (useD (MkD Z (replicateVec Z)))
  print (useD (MkD (S (S Z)) (replicateVec (S (S Z)))))
