{-# LANGUAGE GAcoDTs #-}

module NamedExtra where

data Stream a where
  Cons :: a -> Stream a -> Stream a
  Also :: a -> Stream a -> Stream a
  hd :: Stream a -> a
  tl :: Stream a -> Stream a
