{-# LANGUAGE Haskell2010 #-}
-- A module without DependentTypes withholds no body, so it gives no warning.
module NativeBodyExportWarnH2010 (Nat (..), twice, step) where

data Nat = Zero | Succ Nat

step :: Nat -> Nat
step n = Succ n

twice :: Nat -> Nat
twice n = step (step n)
