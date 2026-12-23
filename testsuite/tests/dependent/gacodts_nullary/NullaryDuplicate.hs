{-# LANGUAGE GAcoDTs #-}

module NullaryDuplicate where

data Stream a where
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

ones :: Stream Int
hd ones = 1
hd ones = 2
tl ones = ones
