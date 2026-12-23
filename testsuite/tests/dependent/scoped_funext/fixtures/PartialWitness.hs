{-# LANGUAGE DependentTypes, Logical #-}
module PartialWitness (project) where

import Data.Type.Equality ((:~:))
import GHC.TerminationMode (funext, funextAt)
import Indexed (IdN, Nat, PlusZ)

project :: %L foreach (n %L :: Nat) -> PlusZ n :~: IdN n
project n = funext @PlusZ @IdN undefined (\w -> funextAt w n)
