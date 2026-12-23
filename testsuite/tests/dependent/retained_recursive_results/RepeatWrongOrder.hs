{-# LANGUAGE DependentTypes #-}
module RepeatWrongOrder where

import Data.Type.Equality ((:~:) (Refl))
import RepeatProvider (N (..), Vec (..), repeatOne (..), repeatTwo (..), repeatVec (..))

wrongOrder :: foreach (tag :: N) -> foreach (child :: N) -> foreach (x :: Bool) ->
              repeatVec (S tag child) x :~: VCons child x (repeatVec child x)
wrongOrder _ _ _ = Refl

wrongPayload :: repeatTwo (S Z Z) :~: repeatOne (S Z Z)
wrongPayload = Refl
