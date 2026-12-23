{-# LANGUAGE DependentTypes #-}
module NativeOpenCharReadbackHidden where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import NativeOpenCharReadbackProvider (hiddenChar)

hidden :: forall (b :: Bool). Proxy b -> hiddenChar b :~: 'λ'
hidden _ = Refl
