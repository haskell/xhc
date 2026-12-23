{-# LANGUAGE LogicalTypes #-}
module LogicalJoinMode where

import GHC.TerminationMode (L)

branch :: Bool -> (Bool %L -> Bool) -> Bool
branch value done = case value of
  False -> done False
  True -> done True

combine :: ((Bool, Bool) %L -> Bool) -> (Bool -> Bool -> Bool -> Bool) -> Bool -> Bool
combine done guard value = branch value (\bit ->
  if guard bit bit bit then done ((,) bit bit) else done ((,) bit False))
