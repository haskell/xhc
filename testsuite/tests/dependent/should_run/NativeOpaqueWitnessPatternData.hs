{-# LANGUAGE DependentTypes, GADTs #-}
module NativeOpaqueWitnessPatternData (Witness (..), Capsule (..)) where

import Data.Type.Equality ((:~:))

data Witness (b :: Bool) where
  Matched :: Bool -> Witness False
  Passed :: Witness True

data Capsule (b :: Bool) where
  Capsule :: foreach (w :: Witness b) -> (w :~: w) -> (b :~: b) -> Capsule b
