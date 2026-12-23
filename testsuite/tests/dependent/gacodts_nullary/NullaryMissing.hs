{-# LANGUAGE GAcoDTs #-}

module NullaryMissing where

data Stream a where
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

ones :: Stream Int
hd ones = 1
