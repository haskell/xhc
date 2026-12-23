{-# LANGUAGE DependentTypes, Logical #-}

-- A logical argument that does not change in the loop. SpecConstr specialises
-- the other argument. It must keep the mode of the logical one.
module LogicalSpecConstrCurried (allTrue) where

import LogicalSpecConstrData

allTrue :: %P Nat %L -> [Bool] %P -> Bool
allTrue n ys = case ys of
  [] -> isZero n
  x : xs -> case xs of
    [] -> x
    y : zs -> if x then allTrue n (y : zs) else isZero n
