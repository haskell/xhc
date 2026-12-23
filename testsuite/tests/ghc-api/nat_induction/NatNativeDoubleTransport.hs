{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module NatNativeDoubleTransport (transport) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import NativeNatSchema (Cells, Count(..), DoubleCount, DoubleCopy)

sameDouble :: foreach (n %L :: Count) -> DoubleCount n :~: DoubleCopy n
sameDouble Empty = Refl
sameDouble (More k) = case sameDouble k of Refl -> Refl

transport :: forall (n %L :: Count) a. Cells (DoubleCount n) a -> Cells (DoubleCopy n) a
transport xs = reflectEq (sameDouble n) xs
