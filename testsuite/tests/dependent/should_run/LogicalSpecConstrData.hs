{-# LANGUAGE DependentTypes, LogicalTypes #-}

module LogicalSpecConstrData (Nat (..), isZero) where

data Nat = Zero | Succ Nat

isZero :: Nat %L -> Bool
isZero n = case n of
  Zero -> True
  Succ _ -> False
{-# NOINLINE isZero #-}
