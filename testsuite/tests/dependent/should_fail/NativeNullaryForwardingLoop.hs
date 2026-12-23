{-# LANGUAGE UnsaturatedTypeFamilies, Modifiers, DataKinds, PolyKinds #-}

-- A nullary family that forwards to a family that calls it again can
-- loop. It still needs UndecidableInstances.
module NativeNullaryForwardingLoop where

import Data.Kind (Type)
import GHC.Matchability (U)

type family Loop :: Type %U -> Type where
  Loop = Back

type family Back (a :: Type) :: Type where
  Back a = Loop a
