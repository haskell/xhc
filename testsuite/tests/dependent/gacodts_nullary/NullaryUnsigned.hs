{-# LANGUAGE GAcoDTs #-}

module NullaryUnsigned where

data Stream a where
  hd :: Stream a -> a

hd ones = 1
