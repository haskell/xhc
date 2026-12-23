-- Roadmap card closed-term-evaluator: a list of Int numerals on the left of a closed call over List Int; the order of the two sides must not matter.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapClosedTermEvaluatorNumeralFirst where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

doubleAll :: List Int -> List Int
doubleAll = map (* 2)

p :: [2, 4, 6] :~: doubleAll [1, 2, 3]
p = Refl
