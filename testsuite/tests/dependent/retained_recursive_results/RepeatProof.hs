{-# LANGUAGE DependentTypes #-}
module RepeatProof where

import Data.Type.Equality ((:~:) (Refl))
import RepeatProvider (N (..), Vec (..), repeatTwo (..), repeatVec (..))

zero :: foreach (x :: Bool) -> repeatVec Z x :~: VNil
zero _ = Refl

step :: foreach (tag :: N) -> foreach (child :: N) -> foreach (x :: Bool) ->
        repeatVec (S tag child) x :~: VCons tag x (repeatVec child x)
step _ _ _ = Refl

closedPayload :: foreach (n :: N) ->
                 repeatTwo (S Z n) :~: VCons Z (S Z (S Z Z)) (repeatVec n (S Z (S Z Z)))
closedPayload _ = Refl
