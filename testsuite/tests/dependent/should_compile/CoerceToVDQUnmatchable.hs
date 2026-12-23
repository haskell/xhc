{-# LANGUAGE DependentTypes, ImpredicativeTypes, TypeFamilies, UndecidableInstances #-}
-- | Coercing an invisible forall to a visible forall succeeds when both
-- sides have the same matchability (@U). Compare typecheck/should_compile/CoerceToVDQ
-- and IMPLEMENTATION-NOTES.md (M1).
module CoerceToVDQUnmatchable where

import Data.Coerce (coerce)
import Data.Kind (Type)
import GHC.Matchability (U)

type S0 = forall (k :: Type) -> @U (k %U -> k)

type family S0Inhabitant (k :: Type) (x :: k) :: k

type ArgKind :: Type -> Type
type family ArgKind a where
  ArgKind (_ (arg :: k)) = k

type S0Consumer :: S0 -> Type
newtype S0Consumer f = Con (f Type Bool)

type family S where
  S = ArgKind (S0Consumer S0Inhabitant)

test :: S
test = coerce @(forall t. t -> t) id
