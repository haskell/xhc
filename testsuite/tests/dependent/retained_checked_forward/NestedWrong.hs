{-# LANGUAGE DependentTypes #-}
module NestedWrong where

import NestedCaller (computed (..), ordered (..), soleComputed (..), soleGhostComputed (..))
import Data.Type.Equality ((:~:) (Refl))
import NestedProvider (Ix, pickIndexed (..), pickPhantom (..), produce (..), producePair (..), seed (..))

wrongPayload :: foreach (b :: Bool) -> foreach (x :: Ix b) -> computed b x :~: produce @b (seed @b x)
wrongPayload _ _ = Refl

wrongOrder :: foreach (b :: Bool) -> foreach (x :: Ix b) -> foreach (y :: Ix b)
           -> ordered b x y :~: producePair @b (seed @b y) (seed @b x)
wrongOrder _ _ _ = Refl

wrongSolePayload :: foreach (b :: Bool) -> soleComputed b :~: pickIndexed b b
wrongSolePayload _ = Refl

wrongSoleGhostPayload :: foreach (b :: Bool) -> soleGhostComputed b :~: pickPhantom b b
wrongSoleGhostPayload _ = Refl
