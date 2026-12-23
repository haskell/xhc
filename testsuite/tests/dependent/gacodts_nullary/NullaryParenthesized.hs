{-# LANGUAGE GAcoDTs #-}

module NullaryParenthesized where

data Stream a where
  hd :: Stream a -> a

ones :: Stream Int
ones = ones
hd (ones) = 1
