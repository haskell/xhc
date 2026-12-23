{-# LANGUAGE ClassMethodHeaders, ExplicitNamespaces, RequiredTypeArguments, TypeAbstractions #-}
module VisibleClassVarsBadInst where

class Bits b where
  bitSize b :: Int

data A = A
data B = B
data C = C
data D = D

instance Bits A where
  bitSize = 1

instance Bits B where
  bitSize Int = 1

instance Bits C where
  bitSize = \(type C) -> 1

instance Bits D where
  bitSize @D = 1
