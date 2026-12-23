-- This client enables no extension. It fires the rewrite rule that SpecConstr
-- attached to the imported function.
module LogicalSpecConstrClient (fire) where

import LogicalSpecConstrCurried
import LogicalSpecConstrData

fire :: Bool -> [Bool] -> Bool
fire y ys = allTrue (Succ Zero) (y : ys)
{-# NOINLINE fire #-}
