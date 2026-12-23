{-# LANGUAGE ClassMethodHeaders, DefaultSignatures, ExplicitNamespaces, MultiParamTypeClasses, TypeAbstractions #-}
module VisibleClassVarsRhsScopeNoStv
  ( Width (..)
  , ExactWidth (..)
  , DefaultWidth (..)
  , Tagged (..)
  , PairWidth (..)
  ) where

class Width b where
  width b :: Int

instance Width Int where
  width Int = 64

instance Width Bool where
  width Bool = 1

instance Width a => Width (Maybe a) where
  width (Maybe a) = width a + 1

instance (Width a, Width b) => Width (Either a b) where
  width (Either a b) = width a + width b

class ExactWidth b where
  exactWidth b :: Int

instance ExactWidth Int where
  exactWidth Int = 32

class DefaultWidth b where
  defWidth b :: Int
  default defWidth b :: ExactWidth b => Int
  defWidth b = exactWidth b + 10

instance DefaultWidth Int

class Tagged b where
  tagCount b :: b -> Int

instance Width a => Tagged (Maybe a) where
  tagCount (Maybe a) Nothing  = width a
  tagCount (Maybe a) (Just _) = width a + 100

class PairWidth a b where
  pairWidth @b a :: Int

instance (Width a, Width b) => PairWidth (Maybe a) (Maybe b) where
  pairWidth @(Maybe b) (Maybe a) = width a + width b
