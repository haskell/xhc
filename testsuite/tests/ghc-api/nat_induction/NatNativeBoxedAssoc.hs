{-# LANGUAGE DependentTypes, LogicalTypes #-}
module NatNativeBoxedAssoc (assoc) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import NativeNatSchema (Append, Count(..))

associate ::
  forall (m %L :: Count) (k %L :: Count). foreach (n %L :: Count) ->
  Append (Append n m) k :~: Append n (Append m k)
associate Empty = Refl
associate (More n) = case associate @m @k n of Refl -> Refl

assoc ::
  forall (n %L :: Count) (m %L :: Count) (k %L :: Count).
  Append (Append n m) k :~: Append n (Append m k)
assoc = reflectEq (associate @m @k n) Refl
