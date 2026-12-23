{-# LANGUAGE ClassMethodHeaders #-}
module VisibleClassVarsBadHeader where

class Pair a b where
  missingVar a :: Int
  dupVar a a b :: Int
