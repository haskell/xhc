{-# LANGUAGE PolyKinds, RequiredTypeArguments, TypeApplications #-}
module Main (main) where

import Data.Kind (Type)
import VisibleClassVarsPolyMixProvider (PolyMix (..), PolySpec (..))

main :: IO ()
main = do
  print (pmix @Bool Int)
  print (pmix @Int Maybe)
  print (pspec @Type @Int @(Type -> Type) Maybe)
