{-# LANGUAGE DependentTypes #-}

-- A case on a call of an imported function with a source table refines the
-- result type. fP comes from the provider with its unfolding, so at -O it is
-- inlined here with its alias case.
module Main where

import GHC.Tuple (Unit)
import NativeCertifiedCallCaseProv

f :: foreach (n :: Nat) (m :: Nat) -> W (add n m)
f n m = case add n m of
  Zero -> WZ
  Succ _ -> WS

g :: foreach (n :: Nat) -> W (pr n)
g n = case pr n of
  Zero -> WZ
  Succ _ -> WS

main :: IO Unit
main = putStrLn (unwords [showW (f (Succ Zero) Zero), showW (f Zero Zero), showW (g (Succ Zero)), showW (fP (Succ (Succ Zero)))])
