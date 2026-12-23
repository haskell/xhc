{-# LANGUAGE GHC2024, DependentTypes, LinearTypes #-}
module DependentLinearRetained where

import Data.Kind (Type)
import GHC.Matchability (U)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a %1 -> Vec n a %1 -> Vec (S n) a

data LBox where
  MkLBox :: foreach (n :: Nat) -> Vec n Int %1 -> LBox

consumeNat :: Nat %1 -> ()
consumeNat Z     = ()
consumeNat (S n) = consumeNat n

keepVec :: foreach (n %1 :: Nat) -> Vec n Int %1 -> ((), Vec n Int)
keepVec n v = case n of
  Z   -> case v of
    VNil -> ((), VNil)
  S m -> case v of
    VCons x xs -> case keepVec m xs of
      ((), ys) -> ((), VCons x ys)

callClosed :: ((), Vec (S Z) Int)
callClosed = keepVec (S Z) (VCons 1 VNil)

callVar :: foreach (k %1 :: Nat) -> Vec k Int %1 -> ((), Vec k Int)
callVar k v = keepVec k v

unboxL :: LBox %1 -> ((), [Int])
unboxL (MkLBox n v) = case n of
  Z   -> case v of
    VNil -> ((), [])
  S _ -> case v of
    VCons x xs -> ((), x : toListL xs)

toListL :: Vec n Int %1 -> [Int]
toListL VNil         = []
toListL (VCons x xs) = x : toListL xs

linUnmatch :: Int %1 %U -> Int
linUnmatch x = x

unmatchLin :: Int %U %1 -> Int
unmatchLin x = x
