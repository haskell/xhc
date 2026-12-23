{-# LANGUAGE DependentTypes #-}
-- The pattern-match checker reports the possible nested rows that are
-- missing, in equations and in a dependent case.
module NativeNestedRetainedMissing where

data Nat = Zero | Succ Nat

upToOne :: foreach (n :: Nat) -> Int
upToOne Zero = 0
upToOne (Succ Zero) = 1

upToOneCase :: foreach (n :: Nat) -> Int
upToOneCase n = case n of
  Succ Zero -> 1
  Zero -> 0
