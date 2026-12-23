{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables #-}
module Sample.FiberTransport (transport) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Sample.Rows (Join, Length(..))

rightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
rightIdentity Start = Refl
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl

transport :: forall (n %L :: Length) (p :: Length -> Type). p (Join n 'Start) -> p n
transport xs = reflectEq (rightIdentity n) xs
