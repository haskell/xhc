{-# LANGUAGE DependentTypes, Logical #-}
module LocalProviderInline (project) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (funext, funextAt)
import Indexed (Nat(..), plus (..))

-- | Project a pointwise proof at a retained logical index.
project :: %L foreach (n %L :: Nat) -> plus n Z :~: n
project n =
  funext @(\n -> plus n Z) @(\n -> n)
    (let prove :: foreach (m %L :: Nat) -> plus m Z :~: m
         prove Z = Refl
         prove (S m) = case prove m of Refl -> Refl
     in prove)
    (\w -> funextAt w n)
