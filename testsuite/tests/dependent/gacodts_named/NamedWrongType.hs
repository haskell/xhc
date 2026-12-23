{-# LANGUAGE GAcoDTs #-}

module NamedWrongType where

data Stream a where
  Cons :: Bool -> Stream a -> Stream a
  hd :: Stream a -> a
  tl :: Stream a -> Stream a
