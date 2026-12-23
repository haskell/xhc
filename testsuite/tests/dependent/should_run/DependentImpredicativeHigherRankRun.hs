{-# LANGUAGE GHC2024, DependentTypes, ImpredicativeTypes #-}
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat deriving Show

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

contra :: ((forall a. foreach (n :: Nat) -> Vec n a -> Nat) -> Nat) -> Nat
contra k = k (\n _ -> n)

contraPoly :: forall r. ((forall a. foreach (n :: Nat) -> Vec n a -> Nat) -> r) -> r
contraPoly k = k (\n _ -> n)

contraDep :: foreach (k :: Nat) -> ((forall a. foreach (n :: Nat) -> Vec n a -> Nat) -> Vec k Int) -> Vec k Int
contraDep _ k = k (\n _ -> n)

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

main :: IO ()
main = do
  let r1 = contra (\f -> f (S Z) (VCons (1 :: Int) VNil))
      r2 = contraPoly (\f -> f (S (S Z)) (VCons 'a' (VCons 'b' VNil)))
      r3 = contraDep (S Z) (\f -> case f (S Z) (VCons True VNil) of
                                    S Z -> VCons 7 VNil
                                    _   -> VCons 0 VNil)
  print (r1, r2, vlen r3)
