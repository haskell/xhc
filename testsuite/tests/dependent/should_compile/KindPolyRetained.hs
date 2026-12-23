{-# LANGUAGE DependentTypes #-}

-- Check that an imported retained-result constructor with a lifted universal
-- kind variable round-trips through interfaces and pattern matches cleanly.
module KindPolyRetained where

import Data.Type.Equality ((:~:) (Refl))
import KindPolyRetainedDefs

mkIs :: forall a. foreach (x :: a) -> Is x
mkIs x = Is x

unIs :: forall a (x :: a). Is x -> a
unIs (Is y) = y

eqIs :: forall a (x :: a) r. Is x -> (foreach (y :: a) -> x :~: y -> r) -> r
eqIs (Is y) k = k y Refl
