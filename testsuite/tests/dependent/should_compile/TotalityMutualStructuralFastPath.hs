{-# LANGUAGE DependentTypes #-}

-- Multi-argument mutual SCC whose non-decreasing arguments generate S_7
-- (5040 > maxSctGraphs = 4096 distinct graphs in matrix closure) while every
-- call strictly decreases the Tree parameter (at different parameter indices
-- across the SCC). Full matrix closure hits maxSctGraphs, whereas the Stage-0
-- structural measure fast path verifies totality directly.
module TotalityMutualStructuralFastPath where

data Tree = Leaf | Branch Tree Tree

{-# TOTAL f0 #-}
f0 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tree -> Int
f0 a b c d e f g Leaf = a + b + c + d + e + f + g
f0 a b c d e f g (Branch l r) =
  f1 l b a c d e f g
    + f1 r b c d e f g a
    + f0 a b c d e f g l

{-# TOTAL f1 #-}
f1 :: Tree -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
f1 Leaf a b c d e f g = a + b + c + d + e + f + g
f1 (Branch l r) a b c d e f g =
  f0 b a c d e f g l
    + f0 b c d e f g a r
    + f1 l a b c d e f g
