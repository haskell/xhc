{-# LANGUAGE DependentTypes #-}

-- A type synonym of promoted constructors as a retained argument gives the
-- same index and the same runtime value as its expansion.
module Main where

import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

type One = Succ Zero
type Two = Succ One

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ k) = 1 + toInt k

fz :: foreach (n :: Nat) -> Fin (Succ n)
fz _ = FZ

count :: foreach (n :: Nat) -> Fin (Succ n) -> Int
count n _ = toInt n

atOne :: Fin (Succ One)
atOne = fz One

nested :: Fin (Succ (Succ One))
nested = fz (Succ One)

main :: IO Unit
main = do
  print (count Two FZ)
  print (count (Succ Two) FZ)
  case (atOne, nested) of
    (FZ, FZ) -> putStrLn "ok"
