{-# LANGUAGE DependentTypes #-}
-- An unexported helper keeps its body, so the body of twice can use it
-- without a warning.
module NativeBodyExportWarnNone (Nat (..), twice (..)) where

data Nat = Zero | Succ Nat

step :: Nat -> Nat
step n = Succ n

twice :: Nat -> Nat
twice n = step (step n)
