{-# LANGUAGE GHC2024, DependentTypes, Modifiers, UndecidableInstances #-}
module NativeMillerCapturedEtaOrder where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Matchability (U)

swapped :: forall (f :: Bool %U -> Bool %U -> Type).
           (\a b -> f b a) :~: f
swapped = Refl
