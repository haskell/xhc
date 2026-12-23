{-# LANGUAGE UnsaturatedTypeFamilies, Modifiers, DataKinds, PolyKinds #-}

-- Proposal #242 (section "Arity"): a nullary family of arrow kind is
-- defined by one equation whose right-hand side is a family. The family
-- terminates, so it must not need UndecidableInstances.
module NativeNullaryForwardingFamily where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

type family Foo (a :: Type) :: Type where
  Foo Int  = Bool
  Foo Char = Int

type family Bar :: Type %U -> Type where
  Bar = Foo

r :: Bar Int :~: Bool
r = Refl
