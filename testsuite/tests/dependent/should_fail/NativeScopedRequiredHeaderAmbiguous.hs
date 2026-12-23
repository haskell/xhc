{-# LANGUAGE DependentTypes, FlexibleContexts, RequiredTypeArguments #-}
module NativeScopedRequiredHeaderAmbiguous where

import Data.Proxy (Proxy(..))
import NativeScopedRequiredHeaderProvider

ambiguous :: forall a. (Super a, OtherSuper a) => foreach (x :: a)
          -> Proxy (first Label @a x)
ambiguous _ = Proxy
