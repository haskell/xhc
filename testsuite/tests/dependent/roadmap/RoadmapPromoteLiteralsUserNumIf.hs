-- Roadmap card promote-literals: numerals at a user Peano type whose fromInteger uses an if expression (the guard form works).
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

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

instance Num Nat where
  (+) = plus
  _ * _ = Z
  n - _ = n
  abs n = n
  signum n = n
  negate n = n
  fromInteger k = if k <= 0 then Z else S (fromInteger (k - 1))

v :: Vec 2 Char
v = 'a' :> 'b' :> VNil

main :: IO Unit
main = print (vlen v)
