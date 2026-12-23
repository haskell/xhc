{-# LANGUAGE ClassMethodHeaders, DerivingStrategies, DerivingVia, ExplicitNamespaces, GeneralizedNewtypeDeriving, PolyKinds, RequiredTypeArguments, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import VisibleClassVariablesProvider

instance Bits Char where
  bitSize Char = 32
  popCount _   = 2

instance Bits (Maybe a) where
  bitSize (Maybe a) = 16
  popCount Nothing  = 0
  popCount (Just _) = 1

instance Mix Char Int Bool where
  mix Bool (_, _, b) = b

newtype MyInt = MyInt Int
  deriving newtype Bits

newtype ViaBool = ViaBool Bool
  deriving Bits via Bool

main :: IO ()
main = do
  print (bitSize Int)
  print (bitSize (type Bool))
  print (popCount (3 :: Int))
  print (bitSize Char)
  print (bitSize (Maybe Int))
  print (mix @Bool Char @Int (1, True, 'x'))
  print (mix Char (1 :: Int, False, 'x'))
  print (mix Bool ('a', 0 :: Int, True))
  print (defBits Int)
  print (defBits Bool)
  print (genBits Int)
  print (polyTag Maybe)
  print (bitSize (type MyInt))
  print (popCount (MyInt 5))
  print (bitSize (type ViaBool))
