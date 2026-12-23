-- Roadmap card dependent-sums: a record type with two constructors that share a dependent field, and an update of it.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

data R
  = A { size :: Nat, letters :: Vec size Char }
  | B { size :: Nat, letters :: Vec size Char, extra :: Int }

count :: R -> Int
count (A _ v) = vlen v
count (B _ v _) = vlen v

main :: IO Unit
main = do
  let r = B Z VNil 0
  print (count (r { size = S Z, letters = 'x' :> VNil }))
