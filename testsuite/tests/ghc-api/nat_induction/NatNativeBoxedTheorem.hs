{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Sample.BoxedTheorem (rightIdentity) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Sample.Rows (Join, Length(..))

retainedRightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
retainedRightIdentity Start = Refl
retainedRightIdentity (Next k) =
  case retainedRightIdentity k of Refl -> Refl

rightIdentity :: forall (n %L :: Length). Join n 'Start :~: n
rightIdentity = reflectEq (retainedRightIdentity n) Refl
