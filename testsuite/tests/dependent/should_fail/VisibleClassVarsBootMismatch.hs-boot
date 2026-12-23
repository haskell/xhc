{-# LANGUAGE ClassMethodHeaders, MultiParamTypeClasses #-}
module VisibleClassVarsBootMismatch where

class Bits b where
  bitSize :: b -> Int

class Reord a b where
  rmeth a b :: (a, b) -> Int
