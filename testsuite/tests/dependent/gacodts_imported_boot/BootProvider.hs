{-# LANGUAGE GAcoDTs #-}

module BootProvider (Stream(Cons), hd, tl) where

data Stream a where
  Cons :: a -> Stream a -> Stream a
  hd :: Stream a -> a
  tl :: Stream a -> Stream a
