-- Roadmap card invisible-binders-in-types: an @k binder in a data declaration with a standalone kind signature.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapInvisibleBindersInTypes where

import Data.Kind (Type)

type P :: forall k. k -> Type
data P @k (a :: k) = MkP

p :: P Int
p = MkP
