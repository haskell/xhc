{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
module NativeForEachQuantConstraintLib where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

instance Eq a => Eq (Vec n a) where
  VNil        == VNil        = True
  VCons x xs  == VCons y ys  = x == y && xs == ys

instance Ord a => Ord (Vec n a) where
  compare VNil         VNil         = EQ
  compare (VCons x xs) (VCons y ys) = compare x y <> compare xs ys

class Tag a b where
  tagVal :: a -> b -> Int

instance Tag a (Vec 'Z a) where
  tagVal _ VNil = 10

instance Tag a (Vec ('S n) a) where
  tagVal _ (VCons _ _) = 20

-- Direct quantified constraint under foreach.
eqVec :: foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a)) => Vec n Int -> Vec n Int -> Bool
eqVec _ v1 v2 = v1 == v2

-- Forwarding a quantified constraint at a symbolic retained index.
forwardEqVec :: foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a)) => Vec n Int -> Vec n Int -> Bool
forwardEqVec n v1 v2 = eqVec n v1 v2

-- Superclass extraction (Ord -> Eq) from a quantified constraint under foreach.
eqVecFromOrd :: foreach (n :: Nat) -> (forall a. Ord a => Ord (Vec n a)) => Vec n Int -> Vec n Int -> Bool
eqVecFromOrd _ v1 v2 = v1 == v2

-- Quantified constraint between two foreach binders.
nestedForeachQC
  :: foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a))
  => foreach (m :: Nat) -> (forall b. Eq b => Eq (Vec m b))
  => Vec n Int -> Vec n Int -> Vec m Char -> Vec m Char -> Bool
nestedForeachQC _ _ v1 v2 w1 w2 = (v1 == v2) && (w1 == w2)

-- Pattern matching a retained index under a quantified constraint.
matchNatQC :: foreach (n :: Nat) -> (forall a. Tag a (Vec n a)) => Vec n Int -> Int
matchNatQC n v = case n of
  Z   -> tagVal (1 :: Int) v + 1
  S _ -> tagVal (2 :: Int) v + 2

-- Quantified constraint after a foreach field in a retained GADT constructor.
data QCBox where
  MkQCBox :: foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a)) => Vec n Int -> Vec n Int -> QCBox

checkQCBox :: QCBox -> Bool
checkQCBox (MkQCBox _ v1 v2) = v1 == v2

-- Wrap a retained index and its quantified constraint into QCBox.
packQCBox :: foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a)) => Vec n Int -> Vec n Int -> QCBox
packQCBox n v1 v2 = MkQCBox n v1 v2
