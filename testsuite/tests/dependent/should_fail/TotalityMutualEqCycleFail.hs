{-# LANGUAGE DependentTypes #-}

-- Negative controls for Stage-0 structural SCT cyclic-SCC pruning:
-- 1. An SctEq-only mutual cycle must be rejected.
-- 2. A swapped-argument non-terminating mutual loop must be rejected.
module TotalityMutualEqCycleFail where

data Tree = Leaf | Branch Tree Tree

{-# TOTAL badEqA #-}
badEqA :: Tree -> Int
badEqA t = badEqB t

{-# TOTAL badEqB #-}
badEqB :: Tree -> Int
badEqB Leaf         = 0
badEqB t@(Branch _ _) = badEqA t

{-# TOTAL badSwapA #-}
badSwapA :: Tree -> Tree -> Int
badSwapA Leaf _ = 0
badSwapA x y    = badSwapB y x

{-# TOTAL badSwapB #-}
badSwapB :: Tree -> Tree -> Int
badSwapB Leaf _ = 0
badSwapB x y    = badSwapA y x
