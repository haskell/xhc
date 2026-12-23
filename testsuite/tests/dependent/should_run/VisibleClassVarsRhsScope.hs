{-# LANGUAGE ClassMethodHeaders, DefaultSignatures, ExplicitNamespaces, RequiredTypeArguments, ScopedTypeVariables, TypeAbstractions, TypeApplications #-}
module Main (main) where

import VisibleClassVarsRhsScopeNoStv

class StvWidth b where
  stvWidth b :: Int

instance StvWidth Int where
  stvWidth Int = 8

instance StvWidth a => StvWidth (Maybe a) where
  stvWidth (Maybe a) = stvWidth a + stvWidth (type a) + 1

class StvDefault b where
  stvDef b :: Int
  default stvDef b :: StvWidth b => Int
  stvDef b = stvWidth b + stvWidth (type b)

instance StvDefault Int

main :: IO ()
main = do
  print (width (Maybe Int))
  print (width (Either Int Bool))
  print (defWidth Int)
  print (tagCount (Maybe Int) (Nothing :: Maybe Int))
  print (tagCount (Maybe Int) (Just (0 :: Int)))
  print (pairWidth @(Maybe Bool) (Maybe Int))
  print (stvWidth (Maybe Int))
  print (stvDef Int)
