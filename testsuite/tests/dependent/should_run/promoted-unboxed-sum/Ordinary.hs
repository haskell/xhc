{-# LANGUAGE NoDependentTypes, UnboxedSums #-}
module Ordinary where

inject :: Bool -> (# Bool | Int #)
inject b = (# b | #)

eliminate :: (# Bool | Int #) -> Bool
eliminate (# b | #) = b
eliminate (# | n #) = n > 0
