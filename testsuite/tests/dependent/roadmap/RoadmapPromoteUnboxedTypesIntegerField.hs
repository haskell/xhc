-- Roadmap card promote-unboxed-types: a promoted constructor with an Integer field and a numeral argument.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapPromoteUnboxedTypesIntegerField where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data P = MkP Integer

data Q :: P -> Type where
  MkQ :: Q (MkP 5)
