{-# LANGUAGE DependentTypes #-}

-- An eta-reduced Type-valued definition checks and certifies like its
-- eta-expanded form.
module NativeEtaReducedLargeElim where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

alias :: Nat -> Type
alias = finSucc

con :: Nat -> Type
con = Fin

at1 :: forall (b :: Nat %U -> Type). b (Succ Zero) -> b (Succ Zero)
at1 x = x

viaAlias :: Fin (Succ (Succ Zero))
viaAlias = at1 @alias FZ

viaCon :: Fin (Succ Zero)
viaCon = at1 @con FZ

sigAlias :: alias Zero :~: Fin (Succ Zero)
sigAlias = Refl

sigCon :: con Zero :~: Fin Zero
sigCon = Refl
