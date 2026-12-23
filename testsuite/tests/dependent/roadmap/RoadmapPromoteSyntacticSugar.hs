-- A finite range supplies the input to a guarded list comprehension.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapPromoteSyntacticSugar where

import Data.Type.Equality ((:~:)(Refl))

type Selected = [b | b <- [False .. True], b]

onlyTrue :: Selected :~: [True]
onlyTrue = Refl
