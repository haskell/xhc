{-# LANGUAGE DependentTypes, FlexibleContexts, PolyKinds, RequiredTypeArguments #-}
module NativeScopedRigidHeaderWrongInferred where

import Data.Proxy (Proxy(Proxy))
import NativeScopedRigidHeaderProvider

wrongDictionary :: forall k (a :: k) (b :: k). Poly @k a Label
                => Proxy a -> Proxy b -> Bool
wrongDictionary _ _ = case scoped (Proxy @b) of Tagged x -> x

ambiguousDictionary :: forall k (a :: k). (Super @k a, OtherSuper @k a)
                    => Proxy a -> Bool
ambiguousDictionary _ = case scoped (Proxy @a) of Tagged x -> x
