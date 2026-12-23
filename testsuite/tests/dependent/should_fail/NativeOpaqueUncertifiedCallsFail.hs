{-# LANGUAGE DependentTypes #-}

-- An opaque call proves nothing: pm Zero is not Int, although the equation
-- pm Zero = Int holds at runtime.
module NativeOpaqueUncertifiedCallsFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

pm :: Nat -> Type
pm Zero = Int

opaque :: pm Zero :~: Int
opaque = Refl
