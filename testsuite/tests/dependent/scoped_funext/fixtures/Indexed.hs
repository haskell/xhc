{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Indexed
  ( Nat(..), PlusZ, IdN, plusZero, plus (..)
  , SNat(..), Pair(..), example, observe12, pointwisePair
  ) where

import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

plusZero :: foreach (n %L :: Nat) -> plus n Z :~: n
plusZero Z = Refl
plusZero (S n) = case plusZero n of Refl -> Refl

type PlusZ :: Nat %L -> Nat
type PlusZ = \n -> plus n Z

type IdN :: Nat %L -> Nat
type IdN = \n -> n

data SNat (n :: Nat) where
  SZ :: SNat Z
  SS :: SNat n -> SNat (S n)

data Pair (n :: Nat) (m :: Nat) where
  Pair :: SNat n -> SNat m -> Pair n m

pointwisePair
  :: foreach (n %L :: Nat) -> foreach (m %L :: Nat)
  -> Pair (PlusZ n) (PlusZ m) -> Pair (IdN n) (IdN m)
pointwisePair n m pair =
  case plusZero n of
    Refl -> case plusZero m of Refl -> pair

example :: Pair (PlusZ (S Z)) (PlusZ (S (S Z)))
example = Pair (SS SZ) (SS (SS SZ))

observe12 :: Pair (S Z) (S (S Z)) -> (Int, Int)
observe12 (Pair n m) = (value n, value m)
  where
    value :: SNat k -> Int
    value SZ = 0
    value (SS x) = 1 + value x
