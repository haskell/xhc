{-# LANGUAGE DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds #-}
module Main where

import Data.List (List)
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat deriving (Show, Eq)

data Vec (n :: Nat) a where
  VNil  :: Vec Zero a
  VCons :: a -> Vec n a -> Vec (Succ n) a

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

len :: List a -> Nat
len []       = Zero
len (_ : xs) = Succ (len xs)

{-# NOINLINE fromList #-}
fromList :: foreach (xs :: List Nat) -> Vec (len xs) Nat
fromList []       = VNil
fromList (x : xs) = VCons x (fromList xs)

{-# NOINLINE idx #-}
idx :: foreach (xs :: List Nat) -> Fin (len xs) -> Nat
idx (x : _)  FZ     = x
idx (_ : xs) (FS i) = idx xs i

testCase :: Int
testCase = case fromList [Zero, Succ Zero] of
  VCons x _ -> case x of
    Zero   -> 0
    Succ _ -> 1

testLetPat :: Nat
testLetPat =
  let VCons _ (VCons y VNil) = fromList [Zero, Succ Zero]
  in y

testIdxCase :: Nat
testIdxCase = case idx [Zero, Succ Zero] (FS FZ) of
  Zero   -> Zero
  Succ n -> Succ n

testNested :: Nat
testNested = case fromList [Succ Zero, Succ (Succ Zero)] of
  VCons x _ -> x

main :: IO Unit
main = do
  print testCase
  print testLetPat
  print testIdxCase
  print testNested
