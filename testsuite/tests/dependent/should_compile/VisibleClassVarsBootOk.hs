{-# LANGUAGE ClassMethodHeaders, MultiParamTypeClasses #-}
module VisibleClassVarsBootOk where

class Bits b where
  bitSize b :: Int

class Reord a b where
  rmeth @b a :: (a, b) -> Int
