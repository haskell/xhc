-- Roadmap card dependency-analysis: a data declaration uses a term function declared later, and a term -> type -> term -> type chain.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data Box = MkBox (Vec (double (S (S Z))) Char)

f :: T -> Int
f (MkT w) = vlen w

data T = MkT (Vec (g MkU) Char)

g :: U -> Nat
g MkU = S (S Z)

data U = MkU

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

unbox :: Box -> Int
unbox (MkBox w) = vlen w

main :: IO Unit
main = do
  print (unbox (MkBox ('a' :> 'b' :> 'c' :> 'd' :> VNil)))
  print (f (MkT ('a' :> 'b' :> VNil)))

double :: Nat -> Nat
double Z = Z
double (S n) = S (S (double n))

data Nat = Z | S Nat
