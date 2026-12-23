{-# LANGUAGE ClassMethodHeaders, TypeApplications #-}
module VisibleClassVarsBadCall where

class Bits b where
  bitSize b :: Int

instance Bits Int where
  bitSize Int = 64

bad :: Int
bad = bitSize @Int
