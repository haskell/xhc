{-# LANGUAGE DependentTypes #-}

-- A composition of promoted functions whose result is a type.
module NativeComposeTypeCallback where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

succN :: Nat -> Nat
succN n = Succ n

callbacks :: (finSucc . succN) Zero :~: Fin (Succ (Succ Zero))
callbacks = Refl

control :: (Fin . succN) Zero :~: Fin (Succ Zero)
control = Refl
