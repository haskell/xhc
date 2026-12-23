{-# LANGUAGE DependentTypes #-}
-- A closed call of a partial retained function on an input that an
-- equation covers reduces by closed evaluation. The pattern-match checker
-- must not refute the constructor that the call evaluates to.
module NativePartialRetainedClosed where

data Nat = Zero | Succ Nat

pick :: foreach (n :: Nat) -> Nat
pick Zero = Zero

data T (b :: Nat) where
  TZ :: T Zero
  TS :: T (Succ m)

onPick :: T (pick Zero) -> Int
onPick TZ = 0

