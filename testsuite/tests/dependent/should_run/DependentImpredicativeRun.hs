{-# LANGUAGE GHC2024, DependentTypes, ImpredicativeTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Exists (data Pack)
import GHC.Sigma (Sigma(Pair))

data Nat = Z | S Nat
  deriving stock (Eq, Show)

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

type DepFn = foreach (n :: Nat) -> Vec n Int -> Nat

f1 :: DepFn
f1 n _ = n

f2 :: DepFn
f2 Z     VNil         = Z
f2 (S _) (VCons _ _)  = S (S Z)

fnsList :: [foreach (n :: Nat) -> Vec n Int -> Nat]
fnsList = [f1, f2]

fnMaybe :: Maybe (foreach (n :: Nat) -> Vec n Int -> Nat)
fnMaybe = Just f1

fnVec :: Vec (S (S Z)) (foreach (n :: Nat) -> Vec n Int -> Nat)
fnVec = VCons f1 (VCons f2 VNil)

someList :: [some (n :: Nat) | Vec n Int]
someList = [Pair Z VNil, Pair (S Z) (VCons 1 VNil)]

existsList :: [exists (n :: Nat). Vec n Int]
existsList = [Pack @Z VNil, Pack @(S Z) (VCons 7 VNil)]

applyAll :: [foreach (n :: Nat) -> Vec n Int -> Nat] -> [Nat]
applyAll []       = []
applyAll (g : gs) = g (S Z) (VCons 9 VNil) : applyAll gs

main :: IO ()
main = do
  print (applyAll fnsList)
  print (case fnMaybe of
    Nothing -> Z
    Just g  -> g (S Z) (VCons 3 VNil))
  print (case fnVec of
    VCons g (VCons h VNil) -> (g Z VNil, h (S Z) (VCons 5 VNil)))
  print [n | Pair n _ <- someList]
  print (length existsList)
