{-# LANGUAGE DependentTypes #-}

-- Type-valued functions with certified equations are total.
module NativeTotalityLargeElim where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

data PairT a b = MkPair a b

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

vecT :: Nat -> Type
vecT Zero     = Bool
vecT (Succ n) = PairT Bool (vecT n)

pick :: Bool -> Type
pick True  = Nat
pick False = Bool

-- A recursive type-valued function with a catch-all row.
depthT :: Nat -> Type
depthT (Succ (Succ n)) = PairT Bool (depthT n)
depthT _               = Bool
