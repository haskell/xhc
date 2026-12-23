{-# LANGUAGE DependentTypes, Logical #-}
module LocalBoolProvider (projectB) where

import BoolIndexed (IdB, NotNot, flipB (..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (funext, funextAt)

projectB :: %L foreach (b %L :: Bool) -> NotNot b :~: IdB b
projectB b =
  funext @NotNot @IdB
    (let prove :: foreach (c %L :: Bool) -> flipB (flipB c) :~: c
         prove False = Refl
         prove True = Refl
     in prove)
    (\w -> funextAt w b)
