{-# LANGUAGE DependentTypes #-}
module WrongDomain where

import Callee (Ix, produce (..))
import Caller (forward (..))
import Data.Type.Equality ((:~:) (Refl))

badKind :: foreach (b :: Bool) -> foreach (v :: Ix b) -> forward b v :~: produce @False v
badKind _ _ = Refl
