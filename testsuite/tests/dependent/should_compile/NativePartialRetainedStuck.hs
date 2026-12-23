{-# LANGUAGE DependentTypes #-}
-- A call of a partial retained function on an open argument stays stuck in
-- a type. The pattern-match checker must not refute a constructor that some
-- call of the function evaluates to: pick Zero is Zero, so TZ is possible.
module NativePartialRetainedStuck where

data Nat = Zero | Succ Nat

pick :: foreach (n :: Nat) -> Nat
pick Zero = Zero

data T (b :: Nat) where
  TZ :: T Zero
  TS :: T (Succ m)

onStuck :: foreach (x :: Nat) -> T (pick x) -> Int
onStuck _ TZ = 0
onStuck _ TS = 1
