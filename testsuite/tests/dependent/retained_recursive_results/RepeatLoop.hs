{-# LANGUAGE DependentTypes #-}
module RepeatLoop where

import Data.Type.Equality ((:~:) (Refl))
import RepeatProvider (N (..), Vec (..), loopVec (..))

loop :: foreach (x :: Bool) -> loopVec Z x :~: VNil
loop _ = Refl
