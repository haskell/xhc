{-# LANGUAGE DependentTypes #-}
module RepeatHiddenProof where

import Data.Type.Equality ((:~:) (Refl))
import RepeatHiddenProvider (shown (..))
import RepeatProvider (N (..), Vec (..), repeatVec (..))

law :: foreach (n :: N) ->
       shown (S Z n) :~: VCons Z (S Z (S Z Z)) (repeatVec n (S Z (S Z Z)))
law _ = Refl
