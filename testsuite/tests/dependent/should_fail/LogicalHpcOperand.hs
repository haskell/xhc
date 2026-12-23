{-# LANGUAGE Logical #-}
module LogicalHpcOperand where

keep :: Bool %L -> Bool
keep b = b

answer :: %P Bool
answer = keep True
