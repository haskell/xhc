{-# LANGUAGE DependentTypes, LogicalTypes #-}
module NatNativeSuccRight (succRight) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import NativeNatSchema (Append, Count(..))

retained :: forall (m %L :: Count). foreach (n %L :: Count) ->
  Append n ('More m) :~: 'More (Append n m)
retained Empty = Refl
retained (More n) = case retained @m n of Refl -> Refl

succRight :: forall (n %L :: Count) (m %L :: Count).
  Append n ('More m) :~: 'More (Append n m)
succRight = reflectEq (retained @m n) Refl
