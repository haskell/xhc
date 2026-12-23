{-# LANGUAGE DependentTypes, FlexibleContexts, PolyKinds, RequiredTypeArguments #-}
module NativeScopedRigidHeaderMissing where

import Data.Proxy (Proxy(Proxy))
import NativeScopedRigidHeaderProvider

missing :: forall k (a :: k). Proxy a -> Bool
missing _ = case scoped @k @a (Proxy @a) of Tagged b -> b
