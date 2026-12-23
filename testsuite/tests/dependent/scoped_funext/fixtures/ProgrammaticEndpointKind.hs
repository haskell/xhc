{-# LANGUAGE DependentTypes, Logical #-}
module ProgrammaticEndpointKind where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Matchability (U)
import GHC.TerminationMode (funext, funextAt)
import Indexed (Nat)

-- | Require funext to reject an explicitly programmatic endpoint.
project :: %L foreach (n %L :: Nat) -> n :~: n
project n =
  funext @((\n -> n) :: Nat %U %P -> Nat) @(\n -> n)
    (\_ -> Refl) (\w -> funextAt w n)
