{-# LANGUAGE DependentTypes #-}
module Main where

import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Vec a (n :: Nat) where
  Nil  :: Vec a Zero
  (:>) :: a -> Vec a n -> Vec a (Succ n)
infixr 5 :>

-- Eisenberg's thesis (3.1.1.5): the unannotated n gets its domain Nat
-- from Vec a n, also below forall a.
lengthRel :: foreach n. forall a. Vec a n -> Nat
lengthRel _ = n

lengthVis :: foreach n -> forall a. Vec a n -> Nat
lengthVis n _ = n

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ k) = 1 + toInt k

main :: IO Unit
main = do
  print (toInt (lengthRel ('a' :> 'b' :> Nil)))
  print (toInt (lengthVis (Succ Zero) (True :> Nil)))
