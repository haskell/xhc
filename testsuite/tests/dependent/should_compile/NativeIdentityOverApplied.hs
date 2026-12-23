{-# LANGUAGE DependentTypes #-}

-- The identity takes more arguments than its own arity. The extra
-- argument applies to the result.
module NativeIdentityOverApplied where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

con :: id Fin (Succ Zero) :~: Fin (Succ Zero)
con = Refl

fun :: id finSucc Zero :~: Fin (Succ Zero)
fun = Refl
