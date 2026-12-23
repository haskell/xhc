{-# LANGUAGE GAcoDTs #-}

module GAcoDTsMixed where

data Stream a where
  Cons :: a -> Stream a -> Stream a
  hd :: Stream a -> a
