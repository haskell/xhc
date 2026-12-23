{-# LANGUAGE DependentTypes, EmptyCase, GADTs, PolyKinds, RankNTypes #-}
-- Check closed evaluation when the open observer cannot bind the
-- refinement coercion in a retained case alternative.
module TotalityWellFoundedClosed where

import Data.Type.Equality ((:~:) (Refl))
import TotalityWellFoundedClosedProofs (LE (..), LT, Nat (..), leRefl, leSuccR, leTrans)

data Acc (x :: Nat) where
  Acc :: (forall y. LT y x -> Acc y) -> Acc x

accBound :: foreach (n :: Nat) -> forall m. LE m n -> Acc m
accBound Zero LEZero = Acc (\v -> case v of {})
accBound (Succ n) le = Acc (\lt -> case leTrans lt le of
  LESucc p -> accBound n p)

accNat :: foreach (n :: Nat) -> Acc n
accNat n = accBound n (leRefl n)

data Value (n :: Nat) = Value Nat

ind :: (foreach (x :: Nat) -> (foreach (y :: Nat) -> LT y x -> Value y) -> Value x)
    -> foreach (n :: Nat) -> Acc n -> Value n
ind step n (Acc prev) = step n (\y proof -> ind step y (prev proof))

data Half (n :: Nat) where
  Half :: foreach (m :: Nat) -> LE m n -> Half n

half :: foreach (n :: Nat) -> Half n
half Zero = Half Zero LEZero
half (Succ Zero) = Half Zero LEZero
half (Succ (Succ n)) = case half n of
  Half m le -> Half (Succ m) (LESucc (leSuccR le))

stepLog :: foreach (n :: Nat) -> (foreach (m :: Nat) -> LT m n -> Value m) -> Value n
stepLog Zero _ = Value Zero
stepLog (Succ Zero) _ = Value Zero
stepLog (Succ (Succ n)) ih = case half n of
  Half m le -> case ih (Succ m) (LESucc (LESucc le)) of
    Value k -> Value (Succ k)

logNat :: foreach (n :: Nat) -> Nat
logNat n = case ind stepLog n (accNat n) of Value r -> r

check :: logNat (Succ (Succ (Succ (Succ Zero)))) :~: Succ (Succ Zero)
check = Refl
