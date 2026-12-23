{-# LANGUAGE DependentTypes #-}
module NativeRetainedReflGivenCycleFail where

import Data.Type.Equality ((:~:) (Refl))

data N = Z | S N

data Box (n :: N) where
  Box :: Box n

same :: Box n -> Box n -> Int
same Box Box = 0

-- The three Givens are cyclic. The solver must stop.
loop :: foreach (c :: N) (d :: N) (e :: N) -> c :~: S (S e) -> d :~: S (S c)
     -> e :~: S (S d) -> Box c -> Box (S d) -> Int
loop _ _ _ Refl Refl Refl bc bd = same bc bd
