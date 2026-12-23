{-# LANGUAGE GAcoDTs #-}

module GAcoDTsMissing where

data Stream a where
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

repeatS :: a -> Stream a
hd (repeatS x) = x
