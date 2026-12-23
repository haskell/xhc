{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fdefer-typed-holes #-}
module HoleFitPluginCandOrderDepRigid where

import Data.Kind (Type)
import GHC.Sigma (Sigma (Pair))
import HoleFitPluginCandOrderProv (polyGreLem)

depRigidHole :: forall a (p :: a -> Type) r1. (Sigma a p -> r1) -> foreach (x :: a) -> p x -> r1 -> r1
depRigidHole _ _ _ y = _
