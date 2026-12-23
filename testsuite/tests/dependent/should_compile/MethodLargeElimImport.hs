{-# LANGUAGE DataKinds, DependentTypes, FlexibleInstances, GADTs, ScopedTypeVariables #-}
module MethodLargeElimImport where

import Data.Type.Equality ((:~:)(Refl))
import MethodLargeElimLib

zero :: result Z :~: Int
zero = Refl

successor :: forall n. result (S n) :~: Bool
successor = Refl

indexedZ :: result IZ :~: Char
indexedZ = Refl

indexedS :: result IS :~: Ordering
indexedS = Refl
