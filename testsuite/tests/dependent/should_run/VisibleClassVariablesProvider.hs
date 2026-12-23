{-# LANGUAGE ClassMethodHeaders, DefaultSignatures, PolyKinds, RequiredTypeArguments, ScopedTypeVariables, TypeAbstractions, TypeApplications #-}
module VisibleClassVariablesProvider
  ( Bits (..)
  , Mix (..)
  , DefaultBits (..)
  , FiniteWidth (..)
  , GenDefaultBits (..)
  , PolyTag (..)
  ) where

class Bits b where
  bitSize b :: Int
  popCount  :: b -> Int

instance Bits Int where
  bitSize Int = 64
  popCount n  = n

instance Bits Bool where
  bitSize _     = 1
  popCount True = 1
  popCount False = 0

class Mix a b c where
  mix @b c @a :: (a, b, c) -> Bool

instance Mix Int Bool Char where
  mix @Bool Char @Int (_, b, _) = b

class DefaultBits b where
  defBits b :: Int
  defBits b = 32

instance DefaultBits Int

instance DefaultBits Bool where
  defBits Bool = 8

class FiniteWidth b where
  finiteWidth b :: Int

instance FiniteWidth Int where
  finiteWidth Int = 64

class GenDefaultBits b where
  genBits b :: Int
  default genBits b :: FiniteWidth b => Int
  genBits b = finiteWidth b

instance GenDefaultBits Int

class PolyTag a where
  polyTag a :: Int

instance PolyTag Maybe where
  polyTag Maybe = 7
