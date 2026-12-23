-- Roadmap card closed-term-evaluator: a closed call of a function that converts with fromIntegral.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapClosedTermEvaluatorFromIntegral where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import Numeric.Natural (Natural)

countN :: List Bool -> Natural
countN xs = fromIntegral (length xs)

p :: countN [True, False] :~: 2
p = Refl
