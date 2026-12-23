-- Roadmap card data-family-promotion: a data-instance constructor is promoted and matched by a closed type family.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module RoadmapDataFamilyPromotion where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data family DF a
data instance DF Bool = DFT | DFF Bool

type family G (x :: DF Bool) :: Type where
  G DFT = Int
  G (DFF b) = Bool

pa :: G DFT :~: Int
pa = Refl

pb :: G (DFF True) :~: Bool
pb = Refl
