{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, ScopedTypeVariables #-}
module NativeScopedHigherProvider (PolyTag(..), mapTagged, polyTagged) where

import Data.Proxy
import NativeScopedBinaryProvider (Tagged, tag)

mapTagged :: forall f. Functor f => foreach (g :: Bool -> Bool) -> foreach (xs :: f Bool)
          -> Tagged (fmap g xs)
mapTagged g xs = tag (fmap @f @Bool @Bool g xs)

class PolyTag (a :: k) where
    polyTag :: Proxy a -> Bool

polyTagged :: forall k (a :: k). PolyTag a => foreach (p :: Proxy a)
           -> Tagged (polyTag p)
polyTagged p = tag (polyTag p)
