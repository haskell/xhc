{-# LANGUAGE GHC2024, DependentTypes, TypeData #-}
module DependentTypeDataForeachFail where

type data TNat = TZ | TS TNat

bad :: foreach (n :: TNat) -> Int
bad _ = 0
