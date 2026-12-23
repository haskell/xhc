{-# LANGUAGE DependentTypes #-}

module ClosedEvalNestedNumeralWrong where

import Data.Type.Equality ((:~:) (Refl))
import ClosedEvalNestedNumeralProvider (Box (..), N (..), twoMore (..))

wrongResult :: twoMore (MkBox 1) :~: S (S Z)
wrongResult = Refl
