{-# LANGUAGE DependentTypes, SizedTypes #-}

module BootProvider (Stream(Cons), hd, tl) where

{-# COINDUCTIVE Stream #-}
data Stream a = Cons a (Stream a)

hd :: Stream a -> a
tl :: Stream a -> Stream a
