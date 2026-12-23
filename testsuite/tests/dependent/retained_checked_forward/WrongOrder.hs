{-# LANGUAGE DependentTypes #-}
module WrongOrder where

import Callee (Ix, producePair (..))
import Caller (forwardSwap (..))
import Data.Type.Equality ((:~:) (Refl))

wrongOrder :: foreach (b :: Bool) -> foreach (x :: Ix b) -> foreach (y :: Ix b) ->
              forwardSwap b x y :~: producePair @b x y
wrongOrder _ _ _ = Refl
