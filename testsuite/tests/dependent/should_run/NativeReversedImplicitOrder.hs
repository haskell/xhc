{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Vec a (n :: Nat) where
  Nil  :: Vec a Zero
  (:>) :: a -> Vec a n -> Vec a (Succ n)
infixr 5 :>

-- GHC Proposal #378 (section 4.14): "We could reverse the order of implicit
-- arguments" in quickLength.
quickLength :: foreach (n :: Nat). forall (a :: Type). Vec a n -> Nat
quickLength @n @_ _ = n

quickLength' :: foreach (n :: Nat). forall (a :: Type). Vec a n -> Nat
quickLength' _ = n

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ n) = 1 + toInt n

main :: IO Unit
main = do
  print (toInt (quickLength @(Succ Zero) ('a' :> Nil)))
  print (toInt (quickLength ('a' :> 'b' :> Nil)))
  print (toInt (quickLength' (True :> Nil)))
