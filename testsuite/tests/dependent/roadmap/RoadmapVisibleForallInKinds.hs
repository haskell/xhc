-- Roadmap card visible-forall-in-kinds: the card example `type TypeRepV :: forall k -> k -> Type`, used as TypeRepV Type Int.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapVisibleForallInKinds where

import Data.Kind (Type)

type TypeRepV :: forall k -> k -> Type
data TypeRepV k a = MkTR

x :: TypeRepV Type Int
x = MkTR
