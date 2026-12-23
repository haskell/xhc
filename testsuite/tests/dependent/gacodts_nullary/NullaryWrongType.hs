{-# LANGUAGE GAcoDTs #-}

module NullaryWrongType where

data Stream a where
  hd :: Stream a -> a

ones :: Bool
ones = True
hd ones = 1
