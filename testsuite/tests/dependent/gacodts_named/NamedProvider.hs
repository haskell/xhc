{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE StrictData, NoLazyFieldAnnotations #-}

module NamedProvider (Stream(Cons), hd, tl, repeatS, Ordinary(..), walkOrdinary) where

data Stream a where
  Cons :: a -> Stream a -> Stream a
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

{-# NOINLINE repeatS #-}
repeatS :: a -> Stream a
hd (repeatS x) = x
tl (repeatS x) = repeatS x

data Ordinary where
  End :: Ordinary
  Step :: Ordinary -> Ordinary

{-# TOTAL walkOrdinary #-}
walkOrdinary :: Ordinary -> Bool
walkOrdinary End = True
walkOrdinary (Step step) = walkOrdinary step
