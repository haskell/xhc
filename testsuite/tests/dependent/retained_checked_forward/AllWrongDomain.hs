{-# LANGUAGE DependentTypes #-}
module AllWrongDomain where

import AllCallee (Ix, produceAll (..))
import AllCaller (allForward (..))
import Data.Type.Equality ((:~:) (Refl))

wrongDomain :: foreach (b :: Bool) -> foreach (v :: Ix b) -> allForward b v :~: produceAll @True v v
wrongDomain _ _ = Refl
