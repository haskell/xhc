{-# LANGUAGE DependentTypes #-}
module DropProof where

import AllCallee (Ix, tag (..))
import AllCaller (dropFromResult (..))
import Data.Type.Equality ((:~:) (Refl))

dropEquation :: foreach (b :: Bool) -> foreach (v :: Ix b) -> dropFromResult b v :~: tag @b v
dropEquation _ _ = Refl
