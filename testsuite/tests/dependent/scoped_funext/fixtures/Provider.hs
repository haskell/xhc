{-# LANGUAGE DependentTypes, Logical #-}
module Provider (project) where

import Data.Type.Equality ((:~:))
import GHC.TerminationMode (funext, funextAt)
import Indexed (IdN, Nat, PlusZ, plusZero)

project :: %L foreach (n %L :: Nat) -> PlusZ n :~: IdN n
project n = funext @PlusZ @IdN plusZero (\w -> funextAt w n)
