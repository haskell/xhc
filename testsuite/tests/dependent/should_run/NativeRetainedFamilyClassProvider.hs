{-# LANGUAGE DependentTypes, FlexibleContexts, TypeFamilies #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
module NativeRetainedFamilyClassProvider where

data family Slot a
data instance Slot (Maybe a) where
  Put :: Show a => foreach (b :: Bool) -> a -> Slot (Maybe a)

data instance Slot Bool where
  Ground :: Show Bool => foreach (b :: Bool) -> Slot Bool

{-# NOINLINE put #-}
put :: Show a => Bool -> a -> Slot (Maybe a)
put b x = Put b x
