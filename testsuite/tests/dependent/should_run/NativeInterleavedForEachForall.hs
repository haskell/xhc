{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ k) = 1 + toInt k

-- An erased forall between two invisible retained binders.
two :: foreach (n :: Nat). forall (a :: Type). foreach (m :: Nat). Vec a n -> Vec a m -> Int
two @n @_ @m _ _ = toInt n * 10 + toInt m

-- Only the first binder is written; m is still in scope.
twoFirst :: foreach (n :: Nat). forall (a :: Type). foreach (m :: Nat). Vec a n -> Vec a m -> Int
twoFirst @n _ _ = toInt n * 10 + toInt m

-- No binder is written; both scope over the body.
twoNone :: foreach (n :: Nat). forall (a :: Type). foreach (m :: Nat). Vec a n -> Vec a m -> Int
twoNone _ _ = toInt n * 10 + toInt m

main :: IO Unit
main = do
  let xs = VCons 'a' VNil
      ys = VCons 'b' (VCons 'c' VNil)
  print (two xs ys, twoFirst xs ys, twoNone xs ys)
