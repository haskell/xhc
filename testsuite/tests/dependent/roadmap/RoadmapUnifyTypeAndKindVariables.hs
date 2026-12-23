-- Roadmap card unify-type-and-kind-variables: a variable bound as a type is used as the kind of a later binder.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapUnifyTypeAndKindVariables where

import Data.Kind (Type)

data R (a :: Type) (b :: a) = MkR

data Q (k :: Type) (a :: k) = MkQ

data U (a :: k) (b :: k) = MkU

r :: R Bool True
r = MkR
