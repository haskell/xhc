{-# LANGUAGE DependentTypes #-}
module NativeClosedLargeElimCallbackProv (Nat (..), Fin (..), applyT (..), finSuccP (..)) where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

applyT :: (Nat -> Type) -> Nat -> Type
applyT f n = f n

finSuccP :: Nat -> Type
finSuccP x = Fin (Succ x)
