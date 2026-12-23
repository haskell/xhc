{-# LANGUAGE DependentTypes, FlexibleContexts, PolyKinds, RequiredTypeArguments #-}
module NativeScopedRigidHeaderAmbiguous where

import Data.Proxy (Proxy(Proxy))
import NativeScopedRigidHeaderProvider

ambiguous :: forall k (a :: k). (Super @k a, OtherSuper @k a)
          => foreach (p :: Proxy a) -> Tagged (pick Label @k @a p)
ambiguous _ = Tagged False
