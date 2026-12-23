{-# LANGUAGE DependentTypes #-}
module NestedWrongKind where

import NestedCaller (computed (..), soleGhostComputed (..))
import Data.Type.Equality ((:~:) (Refl))
import NestedProvider (Ix, flipBit (..), invert (..), pickPhantom (..), produce (..), seed (..))

wrongDomain :: foreach (b :: Bool) -> foreach (x :: Ix b) -> computed b x :~: produce @b (seed @True (invert @b x))
wrongDomain _ _ = Refl

wrongSoleGhostKind :: foreach (b :: Bool) -> soleGhostComputed b :~: pickPhantom True (flipBit b)
wrongSoleGhostKind _ = Refl
