{-# LANGUAGE DependentTypes #-}
module Proof where

import Callee (Ix, produce (..), producePair (..))
import Caller (forward (..), forwardSwap (..))
import Data.Type.Equality ((:~:) (Refl))

forwardEquation :: foreach (b :: Bool) -> foreach (v :: Ix b) -> forward b v :~: produce @b v
forwardEquation _ _ = Refl

swappedEquation :: foreach (b :: Bool) -> foreach (x :: Ix b) -> foreach (y :: Ix b) ->
                   forwardSwap b x y :~: producePair @b y x
swappedEquation _ _ _ = Refl
