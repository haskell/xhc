-- Roadmap card promote-classes: Prelude foldr with an unannotated [] reduces in a type.
-- Desired: this module compiles.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
module RoadmapPromoteClassesFoldrNil where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

l1 :: forall (f :: Bool -> Bool -> Bool) (z :: Bool). foldr f z [] :~: z
l1 = Refl
