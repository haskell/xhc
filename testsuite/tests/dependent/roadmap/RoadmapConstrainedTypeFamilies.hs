-- Roadmap card constrained-type-families: an associated family is well-kinded under its class constraint and reduces at an instance.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module RoadmapConstrainedTypeFamilies where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

class C a where
  type F a :: Type

instance C Int where
  type F Int = Bool

ok :: C a => Proxy a -> Proxy (F a)
ok _ = Proxy

r :: F Int :~: Bool
r = Refl
