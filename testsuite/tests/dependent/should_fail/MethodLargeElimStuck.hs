{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes #-}
module MethodLargeElimStuck where

import Data.Type.Equality ((:~:)(Refl))
import MethodLargeElimLib

stuck :: forall (n :: N). result n :~: Int
stuck = Refl
