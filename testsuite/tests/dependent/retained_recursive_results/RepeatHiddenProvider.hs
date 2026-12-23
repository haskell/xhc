{-# LANGUAGE DependentTypes #-}
module RepeatHiddenProvider (shown (..)) where

import Data.Type.Equality ((:~:) (Refl))
import RepeatProvider (N (..), Vec (..), repeatVec (..))

type Selector = foreach (n :: N) -> Vec N n

helper, shown :: Selector
helper n = repeatVec n (S Z (S Z Z))
shown n = helper n

localLaw :: foreach (n :: N) ->
            shown (S Z n) :~: VCons Z (S Z (S Z Z)) (repeatVec n (S Z (S Z Z)))
localLaw _ = Refl
