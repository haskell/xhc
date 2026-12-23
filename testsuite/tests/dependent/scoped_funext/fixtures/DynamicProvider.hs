{-# LANGUAGE DependentTypes, LogicalTypes #-}
module DynamicProvider (dynamicPair) where

import Data.Type.Equality ((:~:)(Refl))
import Indexed (IdN, Nat, Pair, PlusZ)
import Provider (project)

dynamicPair
  :: foreach (n %L :: Nat) -> foreach (m %L :: Nat)
  -> Pair (PlusZ n) (PlusZ m) -> Pair (IdN n) (IdN m)
dynamicPair n m pair =
  case project n of
    Refl -> case project m of Refl -> pair
