{-# LANGUAGE DependentTypes, LogicalTypes #-}
module BoolTransport (transport) where

import BoolIndexed (IdB, NotNot, Pair)
import BoolProvider (projectB)
import Data.Type.Equality ((:~:)(Refl))

transport
  :: foreach (b %L :: Bool) -> foreach (c %L :: Bool)
  -> Pair (NotNot b) (NotNot c) -> Pair (IdB b) (IdB c)
transport b c pair =
  case projectB b of
    Refl -> case projectB c of Refl -> pair
