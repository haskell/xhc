{-# LANGUAGE DataKinds, DependentTypes, GADTs, ListTuplePuns, PolyKinds, ScopedTypeVariables #-}
module Main where

import Data.Proxy
import NativeScopedBinaryProvider (Tagged(..))
import NativeScopedHigherProvider

forwardMap :: forall f. Functor f => foreach (g :: Bool -> Bool) -> foreach (xs :: f Bool)
           -> Tagged (fmap @f @Bool @Bool g xs)
forwardMap g xs = mapTagged g xs

observeMap :: Functor f => (Bool -> Bool) -> f Bool -> f Bool
observeMap g xs = case forwardMap g xs of
    Tagged result -> result

observePoly :: forall k (a :: k). PolyTag a => Proxy a -> Bool
observePoly p = case polyTagged p of
    Tagged result -> result

instance PolyTag 'True where
    polyTag _ = True

instance PolyTag Int where
    polyTag _ = False

main :: IO ()
main = print (observeMap not (Just True), observePoly (Proxy @'True), observePoly (Proxy @Int))
