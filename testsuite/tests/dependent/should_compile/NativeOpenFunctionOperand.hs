{-# LANGUAGE DependentTypes #-}

-- A function-valued operand of a term function without a certified table.
-- The open evaluator keeps the operand opaque, and readback applies it.
module NativeOpenFunctionOperand where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

data Nat = Zero | Succ Nat

type One = Succ Zero

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

idAt :: forall (b :: Nat %U -> Type). b Zero -> b Zero
idAt x = x

add :: Nat -> Nat -> Nat
add Zero n = n
add (Succ m) n = Succ (add m n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

f2 :: Nat -> Nat -> Type
f2 x y = Fin (Succ (add x y))

apply :: (a -> b) -> a -> b
apply f x = f x

applyN :: (Nat -> Nat) -> Nat -> Nat
applyN f n = f n

myId :: a -> a
myId x = x

comp :: (b -> c) -> (a -> b) -> a -> c
comp f g x = f (g x)

callback :: apply finSucc Zero :~: Fin One
callback = Refl

constructor :: applyN Succ Zero :~: One
constructor = Refl

composed :: comp Fin Succ Zero :~: Fin One
composed = Refl

prelude :: flip f2 Zero Zero :~: Fin One
prelude = Refl

identity :: Fin One
identity = idAt @(myId finSucc) FZ

partial :: Fin One
partial = idAt @(apply finSucc) FZ

{-# TOTAL i #-}
i :: a -> a
i x = x

{-# TOTAL once #-}
once :: (a -> a) -> a -> a
once f x = i f x

oneStep :: foreach (f :: a -> a) -> foreach (x :: a) -> once f x :~: f x
oneStep _ _ = Refl
