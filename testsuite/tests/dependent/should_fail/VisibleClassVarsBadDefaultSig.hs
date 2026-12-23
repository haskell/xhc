{-# LANGUAGE ClassMethodHeaders, DefaultSignatures #-}
module VisibleClassVarsBadDefaultSig where

class Bits b where
  bitSize b :: Int
  default bitSize @b :: Int
  bitSize _ = 64
