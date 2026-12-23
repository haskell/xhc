-- Roadmap card closed-term-evaluator: a closed call over Integer in a type (LIMITATIONS L6).
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapClosedTermEvaluatorInteger where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

addI :: Integer -> Integer
addI x = x + 1

p :: addI 2 :~: 3
p = Refl
