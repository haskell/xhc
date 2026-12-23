{-# LANGUAGE GAcoDTs #-}

module NullaryOrdinary where

data Stream a where
  observe :: Stream a -> a

hd ones = ones
tl (ones) = ones

ordinary :: (Bool, Char)
ordinary = (hd True, tl 'x')
