{-# LANGUAGE DependentTypes #-}
-- SPECIALISE pragmas with foreach signatures (both first-order and
-- function-valued retained domains) at -O1 and -O2 with Core and STG lint.
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat

inc :: Nat -> Nat
inc n = S n

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

sumVec :: Num a => foreach (n :: Nat) -> Vec n a -> a
sumVec Z VNil = 0
sumVec (S n) (VCons x xs) = x + sumVec n xs
-- Exercises both SpecSig (comma-separated) and SpecSigE (single signature).
{-# SPECIALISE sumVec :: foreach (n :: Nat) -> Vec n Int -> Int,
                         foreach (n :: Nat) -> Vec n Integer -> Integer #-}

applyF :: Num a => foreach (f :: Nat -> Nat) -> Vec (f Z) a -> a
applyF f xs = sumVec (f Z) xs
{-# SPECIALISE applyF :: foreach (f :: Nat -> Nat) -> Vec (f Z) Int -> Int #-}

main :: IO ()
main = do
  let n2 = S (S Z)
      v2 = VCons (10 :: Int) (VCons 32 VNil)
      v2i = VCons (100 :: Integer) (VCons 23 VNil)
      v1 = VCons (99 :: Int) VNil
  print (sumVec n2 v2)
  print (sumVec n2 v2i)
  print (applyF inc v1)
