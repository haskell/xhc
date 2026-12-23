{-# LANGUAGE DependentTypes #-}

-- A promoted data constructor at an unmatchable parameter of a promoted
-- term function, as a type constructor already is.
module NativeSourceFamilyConParam where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

compM :: (Nat -> Type) -> (Nat -> Nat) -> Nat -> Type
compM f g x = f (g x)

local :: compM Fin Succ Zero :~: Fin (Succ Zero)
local = Refl

prelude :: (Fin . Succ) Zero :~: Fin (Succ Zero)
prelude = Refl
