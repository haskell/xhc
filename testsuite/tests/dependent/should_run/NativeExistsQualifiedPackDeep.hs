{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DeepSubsumption #-}
module Main where

import GHC.Exists
import GHC.Tuple (Unit)

-- Under DeepSubsumption, a qualified pair in a function result packs too.
-- See NativeExistsQualifiedPack for the other places.

g :: Int -> Int
g = (+ 1)

h :: Int -> Show Int /\ Int
h = g

k :: Bool -> Int -> Show Int /\ Int
k = \_ -> g

main :: IO Unit
main = putStrLn (withEvidence (h 1) show ++ withEvidence (k True 5) show)
