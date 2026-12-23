-- Roadmap card closed-term-evaluator: a closed call over Word in a type (LIMITATIONS L6).
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapClosedTermEvaluatorWord where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

addW :: Word -> Word
addW x = x + 1

p :: addW 2 :~: 3
p = Refl
