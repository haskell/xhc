{-# LANGUAGE DependentTypes #-}

-- Operands of kind Type in open calls: built from type constructors,
-- promoted constructors, rigid variables, and calls of source functions.
module NativeOpenTypeOperands where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

data Nat = Zero | Succ Nat

type One = Succ Zero

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

idAt :: forall (b :: Nat %U -> Type). b Zero -> b Zero
idAt x = x

add :: Nat -> Nat -> Nat
add Zero n = n
add (Succ m) n = Succ (add m n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

localId :: forall a. a -> a
localId x = x

pick :: Nat -> Nat
pick Zero = Succ Zero
pick (Succ n) = n

-- A closed operand with a promoted constructor inside.
closed :: Fin (Succ Zero)
closed = idAt @(const (Fin (Succ Zero))) FZ

-- An operand with a rigid variable.
rigid :: foreach (n :: Nat) -> Fin (Succ n) -> Fin (Succ n)
rigid n x = idAt @(const (Fin (Succ n))) x

-- A source call of kind Type as an operand.
call :: localId @Type (finSucc Zero)
call = FZ

-- A nested Nat-valued source call still evaluates.
nested :: pick (add One Zero) :~: Zero
nested = Refl
