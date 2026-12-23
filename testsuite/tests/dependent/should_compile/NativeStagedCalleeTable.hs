{-# LANGUAGE DependentTypes #-}

-- A term use of a Type-valued function that calls another source function
-- needs the table of the callee before GHC checks the caller. The result
-- must not depend on an unrelated use of the caller elsewhere.
module NativeStagedCalleeTable where

import Data.Kind (Type)
import GHC.Matchability (U)

data Nat = Zero | Succ Nat

type One = Succ Zero

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

add :: Nat -> Nat -> Nat
add Zero n = n
add (Succ m) n = Succ (add m n)

at1V :: forall (b :: Nat %U -> Type) -> b One -> b One
at1V _ x = x

f2 :: Nat -> Nat -> Type
f2 x y = Fin (Succ (add x y))

required :: Fin (Succ One)
required = at1V (f2 Zero) FZ

alias :: Nat -> Nat -> Type
alias = f2

seqUse :: Int
seqUse = f2 `seq` 0
