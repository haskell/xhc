{-# LANGUAGE DependentTypes, ListTuplePuns #-}
module NativeOpenCharPairWrong where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import NativeOpenCharReadbackProvider (literalRight (..))

wrong :: forall (b :: Bool). Proxy b -> literalRight b :~: '(b, 'x')
wrong _ = Refl
