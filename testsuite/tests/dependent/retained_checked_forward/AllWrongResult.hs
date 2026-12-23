{-# LANGUAGE DependentTypes #-}
module AllWrongResult where

import AllCallee (Ix (Token), produceAll (..))
import AllCaller (allForward (..))
import Data.Type.Equality ((:~:) (Refl))

wrongResult :: foreach (b :: Bool) -> foreach (v :: Ix b) -> allForward b v :~: produceAll @b v (Token False)
wrongResult _ _ = Refl
