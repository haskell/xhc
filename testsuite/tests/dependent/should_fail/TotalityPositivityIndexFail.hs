{-# LANGUAGE DataKinds, DependentTypes #-}
-- Negative controls for strict positivity with existentials, equalities, and
-- promoted data constructors.
module TotalityPositivityIndexFail where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:))
import Data.Void (Void)

-- Self-application encoding via higher-kinded existential and equality witness
-- carrying the equated type in a value field.
data BadEqVal (a :: Type) where
  MkBadEqVal :: forall (c :: Type -> Type) (x :: Type). (x :~: c (c ())) -> x -> BadEqVal (c ())

-- Self-application encoding via higher-kinded existential and equality witness
-- with no value field of type b in the GADT itself (b is packed by a caller).
data BadEqIndex (a :: Type) (b :: Type) where
  MkBadEqIndex :: forall (c :: Type -> Type) (b :: Type). (b :~: c (c ())) -> BadEqIndex (c ()) b

-- Negative recursive arrow inside a promoted pair constructor.
data BadPromNeg = MkBadPromNeg (Proxy '(BadPromNeg, BadPromNeg -> Void))

-- Negative existential self-application inside a promoted pair constructor.
data BadPromEx where
  MkBadPromEx :: forall (c :: Type -> Type). Proxy '(c, c (c ()) -> Void) -> BadPromEx
