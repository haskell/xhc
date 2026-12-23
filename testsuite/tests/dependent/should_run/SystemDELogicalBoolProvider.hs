{-# LANGUAGE LogicalTypes #-}

module SystemDELogicalBoolProvider (LogicalBool, forward, select, truth) where

type LogicalBool = Bool %L -> Bool

truth :: LogicalBool
truth x = if x then True else False

forward :: LogicalBool
forward x = truth x

select :: Bool -> LogicalBool
select _ = forward
