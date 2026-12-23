{-# LANGUAGE GAcoDTs #-}

module NamedWrongOrder where

data Stream a where
  Cons :: Stream a -> a -> Stream a
  hd :: Stream a -> a
  tl :: Stream a -> Stream a
