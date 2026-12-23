{-# LANGUAGE DependentTypes, FlexibleContexts, RequiredTypeArguments #-}
module NativeScopedRequiredHeaderWrong where

import Data.Type.Equality ((:~:)(Refl))
import NativePromotedClassHeaderProvider

wrong :: Pick Key Other => foreach (x :: Key) -> requiredFirst Other @Key x :~: False
wrong _ = Refl
