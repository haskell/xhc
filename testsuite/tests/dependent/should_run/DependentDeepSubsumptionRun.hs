{-# LANGUAGE GHC2024, DependentTypes, DeepSubsumption #-}
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat
  deriving stock (Eq, Show)

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

polyLen :: foreach (n :: Nat) -> forall a. Vec n a -> Nat
polyLen n _ = n

useMono :: (foreach (n :: Nat) -> Vec n Int -> Nat) -> Nat
useMono f = f (S Z) (VCons 42 VNil)

contra :: ((forall a. foreach (n :: Nat) -> Vec n a -> Nat) -> Nat) -> Nat
contra k = k (\n _ -> n)

depConst :: foreach (n :: Nat) -> Int
depConst Z     = 0
depConst (S _) = 1

usePlain :: (Nat -> Int) -> Int
usePlain f = f (S Z) + f Z

main :: IO ()
main = do
  print (useMono polyLen)
  print (contra (\f -> f (S (S Z)) (VCons 1 (VCons 2 VNil))))
  print (usePlain depConst)
