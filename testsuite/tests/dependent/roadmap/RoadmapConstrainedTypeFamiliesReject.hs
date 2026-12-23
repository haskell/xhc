-- Roadmap card constrained-type-families: an associated family at a type without a class instance is rejected (no instance C Char).
-- Expected: GHC rejects this module with the diagnostic code in the .stderr file.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module RoadmapConstrainedTypeFamiliesReject where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

class C a where
  type F a :: Type

instance C Int where
  type F Int = Bool

x :: Proxy (F Char)
x = Proxy
