-- Roadmap card dependent-products: a call of a function without checked equations as a retained argument (LIMITATIONS L3). GHC Proposal #378 allows `f (reverse xs)`.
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

vreplicate :: foreach (n :: Nat) -> a -> Vec n a
vreplicate Z _ = VNil
vreplicate (S m) x = x :> vreplicate m x

-- Recursion on Int: no checked equations.
fromInt :: Int -> Nat
fromInt 0 = Z
fromInt k = S (fromInt (k - 1))

mk :: foreach (k :: Int) -> Vec (fromInt k) Char
mk k = vreplicate (fromInt k) 'x'

main :: IO Unit
main = do
  let k = 3 :: Int
  print (vlen (vreplicate (fromInt k) 'x'))
  print (vlen (mk 2))
