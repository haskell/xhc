{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeApplications #-}
module MethodLargeElimPoly where

import Data.Type.Equality ((:~:) (Refl))
import Data.Proxy (Proxy (Proxy))
import MethodLargeElimPolyLib

empty :: result (Empty :: Box Bool) :~: Bool
empty = Refl

explicit :: result ((Empty) @Bool) :~: Bool
explicit = Refl

full :: forall (b :: Bool). result (Full b) :~: Proxy Bool
full = Refl

other :: forall (c :: Char). result (Full c) :~: Proxy Char
other = Refl

context :: forall (m :: Maybe Bool). result (Wrap m) :~: Proxy (Maybe Bool)
context = Refl

retained :: forall a. HasType a => foreach (x :: a) -> Proxy (result x)
retained _ = Proxy

scoped :: Proxy (Proxy Bool)
scoped = retained (Wrap False)
