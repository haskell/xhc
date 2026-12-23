{-# LANGUAGE DependentTypes, Logical #-}
module GenericEscape where

import Data.Type.Equality ((:~:)(Refl))
import GenericContext (transport)
import GHC.TerminationMode (funext, funextAt)
import Indexed (IdN, Nat(..), PlusZ, plus (..))

project :: %L foreach (n %L :: Nat) -> PlusZ n :~: IdN n
project n =
  funext @PlusZ @IdN
    (let prove :: foreach (m %L :: Nat) -> plus m Z :~: m
         prove Z = Refl
         prove (S m) = case prove m of Refl -> Refl
     in prove)
    (\w -> case transport @((:~:) PlusZ) w Refl of
      Refl -> funextAt w n)
