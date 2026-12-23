{-# LANGUAGE DependentTypes #-}

-- A case on a call of a function with a source table refines the result
-- type, as a case on a call of a retained function variable does. 'add' has
-- two arguments and 'pr' has one.
module Main where

import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

add :: Nat -> Nat -> Nat
add Zero m = m
add (Succ n) m = Succ (add n m)

pr :: Nat -> Nat
pr Zero = Zero
pr (Succ n) = n

data W (n :: Nat) where
  WZ :: W Zero
  WS :: W (Succ k)

showW :: W n -> String
showW WZ = "WZ"
showW WS = "WS"

f :: foreach (n :: Nat) (m :: Nat) -> W (add n m)
f n m = case add n m of
  Zero -> WZ
  Succ _ -> WS

g :: foreach (n :: Nat) -> W (pr n)
g n = case pr n of
  Zero -> WZ
  Succ _ -> WS

main :: IO Unit
main = do
  putStrLn (showW (f (Succ Zero) Zero) ++ " " ++ showW (f Zero Zero))
  putStrLn (showW (g (Succ Zero)) ++ " " ++ showW (g (Succ (Succ Zero))))
