{-# LANGUAGE DependentTypes, Logical #-}
module PartialEndpoint where

import Data.Type.Equality ((:~:))
import EndpointControls (Partial, Nat, partialAt)
import GHC.TerminationMode (funext, funextAt)

project :: %L foreach (n %L :: Nat) -> Partial n :~: Partial n
project n = funext @Partial @Partial partialAt (\w -> funextAt w n)
