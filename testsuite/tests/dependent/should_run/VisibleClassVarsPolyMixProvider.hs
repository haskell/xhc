{-# LANGUAGE ClassMethodHeaders, MultiParamTypeClasses, PolyKinds #-}
module VisibleClassVarsPolyMixProvider (PolyMix (..), PolySpec (..)) where

class PolyMix a b where
  pmix @b a :: Int

instance PolyMix Int Bool where
  pmix Int = 42

instance PolyMix Maybe Int where
  pmix Maybe = 99

class PolySpec (a :: k1) (b :: k2) where
  pspec @k2 @b @k1 a :: Int

instance PolySpec Maybe Int where
  pspec Maybe = 7
