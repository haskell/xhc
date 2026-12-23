-- Roadmap card dependent-core-language: native dependent Core passes Core, STG and Cmm Lint at -O2 and runs.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Sigma (Sigma (Pair))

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

vfilter :: (a -> Bool) -> Vec n a -> some (m :: Nat) | Vec m a
vfilter _ VNil = Pair Z VNil
vfilter p (x :> xs) = case vfilter p xs of
  Pair m ys -> if p x then Pair (S m) (x :> ys) else Pair m ys

main :: IO Unit
main = case vfilter even (1 :> 2 :> 3 :> 4 :> VNil :: Vec (S (S (S (S Z)))) Int) of
  Pair _ ys -> print (vlen ys + vlen (vreplicate (S Z) 'x'))
