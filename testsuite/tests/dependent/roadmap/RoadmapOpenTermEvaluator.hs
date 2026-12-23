-- Roadmap card open-term-evaluator: the card example `x :: forall a. Num a => id a`, open list equations, and an inductive proof over a retained callback.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import Prelude hiding (length)

data Nat = Z | S Nat

length :: List a -> Nat
length [] = Z
length (_ : xs) = S (length xs)

x :: forall a. Num a => id a
x = 42

l1 :: forall a (y :: a) (ys :: List a). length (y : ys) :~: S (length ys)
l1 = Refl

mapLen :: foreach (f :: Bool -> Bool) -> foreach (xs :: List Bool) -> length (map f xs) :~: length xs
mapLen _ [] = Refl
mapLen f (_ : ys) = case mapLen f ys of Refl -> Refl

main :: IO Unit
main = do
  print (x :: Int)
  case mapLen not [True, False] of Refl -> putStrLn "ok"
