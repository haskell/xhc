{-# LANGUAGE ClassMethodHeaders, MultiParamTypeClasses #-}
module VisibleClassVarsBootMismatch where

class Bits b where
  bitSize b :: b -> Int

class Reord a b where
  rmeth b a :: (a, b) -> Int
