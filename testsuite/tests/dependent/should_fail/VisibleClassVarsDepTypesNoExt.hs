{-# LANGUAGE DependentTypes #-}
module VisibleClassVarsDepTypesNoExt where

class Bits b where
  bitSize b :: Int
