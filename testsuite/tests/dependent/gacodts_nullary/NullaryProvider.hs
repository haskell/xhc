{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE Strict #-}

module NullaryProvider (Stream, hd, tl, ones, twos, bottomTail, ordinary) where

data Stream a where
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

ones, twos, bottomTail :: Stream Int
hd ones = 1
hd twos = 2
hd bottomTail = 3

ordinary :: Bool -> Bool
ordinary (x) = x

tl ones = twos
tl twos = ones
tl bottomTail = error "tail must stay lazy"
