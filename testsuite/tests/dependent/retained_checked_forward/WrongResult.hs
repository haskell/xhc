{-# LANGUAGE DependentTypes #-}
module WrongResult where

import Callee (Ix, wrong (..))
import Caller (forward (..))
import Data.Type.Equality ((:~:) (Refl))

badResult :: foreach (b :: Bool) -> foreach (v :: Ix b) -> forward b v :~: wrong @b v
badResult _ _ = Refl
