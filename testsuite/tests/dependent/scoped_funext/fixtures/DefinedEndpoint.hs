{-# LANGUAGE DependentTypes, Logical #-}
module DefinedEndpoint where

import Data.Type.Equality ((:~:)(Refl))
import EndpointControls (Defined, Nat)
import GHC.TerminationMode (funext, funextAt)

project :: %L foreach (n %L :: Nat) -> Defined n :~: Defined n
project n =
  funext @Defined @Defined
    (let prove :: foreach (m %L :: Nat) -> Defined m :~: Defined m
         prove _ = Refl
     in prove)
    (\w -> funextAt w n)
