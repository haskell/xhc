{-# LANGUAGE GAcoDTs #-}

module NullaryMixed where

data Stream a where
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

ones :: Stream Int
ones = ones
hd ones = 1
tl ones = ones
