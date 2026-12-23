-- Roadmap card dependent-products: foreach with a run-time argument, a dependent match, foreach callbacks, and a certified call as the argument.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import System.Environment (getArgs)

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

fromInt :: Int -> Nat
fromInt 0 = Z
fromInt k = S (fromInt (k - 1))

double :: Nat -> Nat
double Z = Z
double (S n) = S (S (double n))

applyDep :: (foreach (n :: Nat) -> Vec n Char) -> foreach (m :: Nat) -> Vec m Char
applyDep k m = k m

doubled :: foreach (m :: Nat) -> Vec (double m) Char
doubled m = vreplicate (double m) 'x'

main :: IO Unit
main = do
  args <- getArgs
  let n = fromInt (3 + length args)
  print (vlen (vreplicate n 'x'))
  print (vlen (applyDep (\k -> vreplicate k 'a') (S (S Z))))
  print (vlen (doubled (S (S Z))))
