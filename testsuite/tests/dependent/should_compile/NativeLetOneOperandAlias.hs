{-# LANGUAGE DependentTypes #-}

-- A local function whose body applies one operand unfolds in types, as a
-- body with two operands does.
module NativeLetOneOperandAlias where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

succN :: Nat -> Nat
succN n = Succ n

mk :: foreach (k :: Nat -> Nat) -> Fin (k Zero) -> Fin (k Zero)
mk _ x = x

retained :: foreach (s :: Nat -> Nat) -> Fin (s Zero) -> Fin (s Zero)
retained s x = mk k x
  where
    k y = s y

checked :: Fin (Succ Zero)
checked =
  let k :: Nat -> Nat
      k = succN
      v :: Fin (k Zero)
      v = FZ
  in v

etaChecked :: Fin (Succ Zero)
etaChecked =
  let k :: Nat -> Nat
      k y = succN y
      v :: Fin (k Zero)
      v = FZ
  in v
