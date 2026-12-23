{-# LANGUAGE DependentTypes, Logical #-}
module LocalProviderDirect (project) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (funext, funextAt)
import Indexed (IdN, Nat(..), PlusZ, plus (..))

project :: %L foreach (n %L :: Nat) -> PlusZ n :~: IdN n
project n =
  funext @PlusZ @IdN
    (let prove :: foreach (m %L :: Nat) -> plus m Z :~: m
         prove Z = Refl
         prove (S m) = case prove m of Refl -> Refl
     in prove)
    (\w -> funextAt w n)
