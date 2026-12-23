{-# LANGUAGE DependentTypes, Logical #-}
module GenericArrowEscape where

import Data.Kind (Type)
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
    (\w ->
      let transport :: forall (c :: (Nat %L -> Nat) -> Type). c PlusZ -> c IdN
          transport x = case w of Refl -> x
      in case transport @((:~:) PlusZ) Refl of
        Refl -> funextAt w n)
