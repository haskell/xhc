{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeOperators #-}

-- Check that SpecConstr specializes and unrolls small closed static foreach
-- indices and recursive equality proofs at -O2 without -ferase-total-proofs
-- or UnivCo, and ignores unlifted constructor fields safely.
module NativeSpecConstrStaticIndex
  ( Nat(..)
  , Vec(..)
  , Box(..)
  , plus
  , plusZero3
  , repVec3
  , repVecPoly
  , loopUnliftedBox
  ) where

import Data.Type.Equality ((:~:)(..))
import GHC.Exts (Int(..))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     m = m
plus (S n) m = S (plus n m)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

plusZero :: foreach (n :: Nat) -> plus n Z :~: n
plusZero Z     = Refl
plusZero (S k) = case plusZero k of Refl -> Refl

plusZero3 :: plus (S (S (S Z))) Z :~: S (S (S Z))
plusZero3 = plusZero (S (S (S Z)))

repVec :: foreach (n :: Nat) -> a -> Vec a n
repVec Z     _ = VNil
repVec (S k) x = VCons x (repVec k x)

repVec3 :: Int -> Vec Int (S (S (S Z)))
repVec3 x = repVec (S (S (S Z))) x

repVecPoly :: a -> Vec a (S (S (S Z)))
repVecPoly x = repVec (S (S (S Z))) x

data Box = MkBox Int

loopBox :: foreach (b :: Box) -> Int -> Int
loopBox b@(MkBox n) k
  | k <= 0    = n
  | otherwise = case b of
                  MkBox _ -> loopBox b (k - 1)

{-# NOINLINE loopUnliftedBox #-}
loopUnliftedBox :: Int -> Int -> Int
loopUnliftedBox n k = case n + 1 of
  I# x# -> loopBox (MkBox (I# x#)) k
