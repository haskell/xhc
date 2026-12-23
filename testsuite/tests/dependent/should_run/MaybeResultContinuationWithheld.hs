{-# LANGUAGE DependentTypes #-}
module MaybeResultContinuationWithheld where

import Data.Type.Equality ((:~:) (Refl))
import MaybeResultContinuationProvider (Depth (..), walk (..))

zeroLaw :: foreach (b :: Bool) -> walk Zero b :~: Just b
zeroLaw _ = Refl
