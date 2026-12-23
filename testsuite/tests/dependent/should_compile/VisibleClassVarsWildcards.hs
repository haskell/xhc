{-# LANGUAGE ClassMethodHeaders, ExplicitNamespaces, NamedWildCards, PolyKinds #-}
module VisibleClassVarsWildcards where

import Data.Proxy (Proxy)

class Width a where
  width a :: Int
  width _b = 0

instance Width Int where
  width Int = 64

instance Width (Maybe a) where
  width (Maybe _) = 1

class NamedWidth a where
  nwidth a :: Int

instance NamedWidth (Maybe a) where
  nwidth (type (Maybe _x)) = 1

instance NamedWidth (Either a b) where
  nwidth (Either _ _y) = 2

instance NamedWidth (Proxy (a :: k)) where
  nwidth (Proxy _) = 3

class UseWild a where
  useWild a :: Int

instance Width a => UseWild (Maybe a) where
  useWild (Maybe _x) = width _x + 1

class UseWildTy a where
  useWildTy a :: Int

instance Width a => UseWildTy (Maybe a) where
  useWildTy (type (Maybe _x)) = width (type _x) + 1

checkAll :: (Int, Int, Int, Int, Int, Int)
checkAll =
  ( width (Maybe Int)
  , nwidth (Maybe Bool)
  , nwidth (Either Int Bool)
  , nwidth (Proxy Int)
  , useWild (Maybe Int)
  , useWildTy (Maybe Int)
  )
