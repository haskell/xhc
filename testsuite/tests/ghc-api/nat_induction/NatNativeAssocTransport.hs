{-# LANGUAGE DependentTypes, LogicalTypes #-}
module NatNativeAssocTransport (transport) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import NativeNatSchema (Append, Cells, Count(..))

associate ::
  forall (m %L :: Count) (k %L :: Count). foreach (n %L :: Count) ->
  Append (Append n m) k :~: Append n (Append m k)
associate Empty = Refl
associate (More n) = case associate @m @k n of Refl -> Refl

transport ::
  forall (n %L :: Count) (m %L :: Count) (k %L :: Count) a.
  Cells (Append (Append n m) k) a -> Cells (Append n (Append m k)) a
transport payload = reflectEq (associate @m @k n) payload
