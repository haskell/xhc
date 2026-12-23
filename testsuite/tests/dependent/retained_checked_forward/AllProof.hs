{-# LANGUAGE DependentTypes #-}
module AllProof where

import AllCallee (Ix, produceAll (..))
import AllCaller (allForward (..))
import Data.Type.Equality ((:~:) (Refl))

allEquation :: foreach (b :: Bool) -> foreach (v :: Ix b) -> allForward b v :~: produceAll @b v v
allEquation _ _ = Refl
