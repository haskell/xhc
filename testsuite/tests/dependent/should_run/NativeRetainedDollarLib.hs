{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, RankNTypes #-}
{-# LANGUAGE StandaloneKindSignatures, TypeApplications #-}
module NativeRetainedDollarLib (P, Retained (..), construct) where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import GHC.Matchability (Matchability)

data P (b :: Bool)

type Retained :: forall {m :: Matchability}. (Bool %m -> Type) -> Type
data Retained f where
  MkRetained :: forall {m :: Matchability} (f :: Bool %m -> Type).
    foreach (tag :: Bool) ->
    (forall (a :: Type). foreach (b :: Bool) -> Proxy tag -> Proxy a -> Proxy (f b)) ->
    Retained f

construct :: (forall (a :: Type). foreach (b :: Bool) -> Proxy True -> Proxy a -> Proxy (P b))
          -> Retained P
construct callback = MkRetained @P True callback
