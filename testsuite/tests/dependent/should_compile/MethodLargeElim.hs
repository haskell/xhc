{-# LANGUAGE DataKinds, DependentTypes, FlexibleInstances, GADTs, ScopedTypeVariables #-}
module MethodLargeElim where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data N = Z | S N

class HasType a where
  result :: a -> Type

instance HasType N where
  result Z = Int
  result (S _) = Bool

data Indexed n where
  IZ :: Indexed Z
  IS :: Indexed (S Z)

instance HasType (Indexed Z) where
  result IZ = Char

instance HasType (Indexed (S Z)) where
  result IS = Ordering

zero :: result Z :~: Int
zero = Refl

successor :: forall n. result (S n) :~: Bool
successor = Refl

indexedZ :: result IZ :~: Char
indexedZ = Refl

indexedS :: result IS :~: Ordering
indexedS = Refl
