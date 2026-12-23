-- Roadmap card function-promotion: a nullary Int constant as the argument of a closed call in a type (LIMITATIONS L6).
-- Desired: this module compiles.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapFunctionPromotionIntConstant where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

two :: Int
two = 2

addOne :: Int -> Int
addOne x = x + 1

p :: addOne two :~: 3
p = Refl
