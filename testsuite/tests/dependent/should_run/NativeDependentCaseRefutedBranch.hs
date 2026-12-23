{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wall -Werror #-}
-- A dependent case omits a constructor that an earlier GADT match refutes.
module Main (main) where

import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Vec (n :: Nat) a where
  Nil  :: Vec Zero a
  Cons :: a -> Vec n a -> Vec (Succ n) a

-- After the Cons match, n is a successor, so the case has no Zero branch.
count :: foreach (n :: Nat) -> Vec n Bool -> Int
count _ Nil = 0
count n (Cons _ w) = case n of
  Succ k -> 1 + count k w

main :: IO Unit
main = print (count (Succ (Succ Zero)) (Cons True (Cons False Nil)))
