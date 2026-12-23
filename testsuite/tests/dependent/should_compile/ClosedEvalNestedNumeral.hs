{-# LANGUAGE DependentTypes #-}

module ClosedEvalNestedNumeral where

import Data.Type.Equality ((:~:) (Refl))
import ClosedEvalNestedNumeralProvider (Box (..), N (..), twoMore (..))

literalAlone :: (1 :: N) :~: S Z
literalAlone = Refl

directCon :: twoMore (MkBox (S Z)) :~: S (S (S Z))
directCon = Refl

nestedNumeral :: twoMore (MkBox 1) :~: S (S (S Z))
nestedNumeral = Refl

nestedAnnotatedNumeral :: twoMore (MkBox (1 :: N)) :~: S (S (S Z))
nestedAnnotatedNumeral = Refl
