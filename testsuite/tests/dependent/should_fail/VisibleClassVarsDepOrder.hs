{-# LANGUAGE ClassMethodHeaders, PolyKinds #-}
module VisibleClassVarsDepOrder where

class KindDep (b :: k) where
  badOrder b @k :: Int
