{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

succN :: Nat -> Nat
succN n = S n

f :: foreach (n :: Nat) -> Vec n Int -> Int
f Z     VNil        = 0
f (S _) (VCons x _) = x

applyFun :: foreach (h :: Nat -> Nat) -> Proxy (h Z) -> Int
applyFun h _ = natToInt (h Z)

main :: IO ()
main = do
  print ((f :: foreach (n :: Nat) -> Vec n Int -> Int) Z VNil)
  print ((f :: foreach (n :: Nat) -> Vec n Int -> Int) (S Z) (VCons 7 VNil))
  print (((\n v -> case v of { VNil -> natToInt n; VCons x _ -> x + natToInt n })
          :: foreach (n :: Nat) -> Vec n Int -> Int) (S Z) (VCons 10 VNil))
  print ((applyFun :: foreach (h :: Nat -> Nat) -> Proxy (h Z) -> Int) succN Proxy)
