{-# LANGUAGE DataKinds, DependentTypes #-}
module MethodLargeElimIncoherent where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Bit = On | Off

class HasType a where
  result :: a -> Type

instance {-# INCOHERENT #-} HasType Bit where
  result On = Int
  result Off = Bool

forbidden :: result On :~: Int
forbidden = Refl
