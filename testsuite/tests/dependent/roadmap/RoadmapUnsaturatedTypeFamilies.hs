-- Roadmap card unsaturated-type-families: a %U Map takes a partially applied type family and a partially applied type synonym.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module RoadmapUnsaturatedTypeFamilies where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Matchability (U)
import GHC.Tuple (Tuple2)

type Map :: (a %U -> b) -> List a -> List b
type family Map f xs where
  Map _ [] = []
  Map f (x : xs) = f x : Map f xs

type family F a where
  F Int = Bool
  F Bool = Int

type Twice a = Tuple2 a a

p :: Map F [Int, Bool] :~: [Bool, Int]
p = Refl

q :: Map Twice [Int] :~: [Tuple2 Int Int]
q = Refl
