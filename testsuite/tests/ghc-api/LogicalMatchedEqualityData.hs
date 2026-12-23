{-# LANGUAGE DependentTypes, GADTs, PolyKinds #-}

module LogicalMatchedEqualityData where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import Unsafe.Coerce (UnsafeEquality (UnsafeRefl))

-- The constructor stores the equality.
data IsTrue (b :: Bool) where
  IsTrue :: IsTrue True

-- The constructor stores a dictionary of the equality.
data Context (b :: Bool) where
  Context :: forall (b :: Bool). (b ~ True) => Context b

-- Types with a parameter that a projection can take out of an equality.
data Part (b :: Bool) = Part
data Nest (a :: Type) = Nest
data App (t :: Type -> Type) = App
data Poly (a :: k) = Poly
data Box = B (Type -> Type)
data Boxed (b :: Box) = Boxed

-- The test takes the type constructors from these types.
honest :: True :~: True
honest = Refl

unsafe :: UnsafeEquality True True
unsafe = UnsafeRefl
