{-# LANGUAGE DependentTypes #-}
module NativeOpenCharReadbackWrong where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import NativeOpenCharReadbackProvider (literalChar (..))

wrong :: forall (b :: Bool). Proxy b -> literalChar b :~: 'x'
wrong _ = Refl
