{-# LANGUAGE DependentTypes #-}
module Data.Nat.Dependent
  ( Nat (..)
  , plus (..)
  , eqNat (..)
  , natToInt
  ) where

import Prelude (Bool (..), Int, (+))

data Nat = Zero | Succ Nat

plus :: Nat -> Nat -> Nat
plus Zero n     = n
plus (Succ m) n = Succ (plus m n)

eqNat :: Nat -> Nat -> Bool
eqNat Zero Zero         = True
eqNat (Succ m) (Succ n) = eqNat m n
eqNat _ _               = False

natToInt :: Nat -> Int
natToInt Zero     = 0
natToInt (Succ n) = 1 + natToInt n
