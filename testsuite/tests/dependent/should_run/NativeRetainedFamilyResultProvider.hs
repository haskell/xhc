{-# LANGUAGE DependentTypes, TypeFamilies #-}
module NativeRetainedFamilyResultProvider where

data family Pick (b :: Bool)
data instance Pick b where
  Choose :: foreach (b :: Bool) -> Pick b

data family Table a
data instance Table (Maybe a) where
  Fixed :: foreach (b :: Bool) -> Table (Maybe Int)
  Value :: foreach (b :: Bool) -> forall a. a -> Table (Maybe a)
