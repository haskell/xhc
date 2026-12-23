{-# LANGUAGE DependentTypes, FlexibleContexts, PolyKinds, RequiredTypeArguments #-}
module NativeScopedRigidHeaderWrong where

import Data.Proxy (Proxy(Proxy))
import NativeScopedRigidHeaderProvider

wrongTypeArgument :: Poly @Bool True Label => Bool
wrongTypeArgument = case scoped @Bool @True (Proxy @False) of Tagged b -> b
