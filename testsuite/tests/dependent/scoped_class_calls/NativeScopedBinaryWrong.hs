{-# LANGUAGE DataKinds, DependentTypes, ScopedTypeVariables #-}
module NativeScopedBinaryWrong where

import Data.Type.Equality
import NativeScopedBinaryProvider

wrongForward :: forall a. Eq a => foreach (x :: a) -> foreach (y :: a)
             -> Tagged (x == y)
wrongForward x y = eqTagged y x

wrongEquality :: forall a. Eq a => foreach (x :: a) -> foreach (y :: a)
              -> (x == y) :~: (y == x)
wrongEquality _ _ = Refl
