{-# LANGUAGE DependentTypes #-}

-- A partial call of a term function at an unmatchable arrow kind. GHC
-- checks the call as a type lambda with one binder for each missing
-- argument.
module NativeEtaPartialCall where

import Data.Kind (Type)
import GHC.Matchability (U)

data Nat = Zero | Succ Nat

type One = Succ Zero

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

idAt :: forall (b :: Nat %U -> Type). b Zero -> b Zero
idAt x = x

at1V :: forall (b :: Nat %U -> Type) -> b One -> b One
at1V _ x = x

atT :: forall (f :: Type %U -> Type). f Int -> f Int
atT x = x

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

myConst :: a -> b -> a
myConst x _ = x

localId :: forall a. a -> a
localId x = x

prelude :: Fin One
prelude = idAt @(const (Fin One)) FZ

local :: Fin One
local = idAt @(myConst (Fin One)) FZ

required :: Fin One
required = at1V (const (Fin One)) FZ

typeArgument :: Int
typeArgument = atT @(localId @Type) 5

composed :: Fin (Succ One)
composed = idAt @(finSucc . Succ) FZ
