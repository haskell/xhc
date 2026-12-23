{-# LANGUAGE DependentTypes, LogicalTypes, MagicHash #-}

module Main (main) where

import GHC.Exts (Int (I#))

import LogicalSpecConstrClient
import LogicalSpecConstrCurried
import LogicalSpecConstrData

-- The logical argument grows in each recursive call.
grow :: Nat %L -> Bool
grow n = case n of
  Zero -> True
  Succ Zero -> False
  Succ (Succ Zero) -> grow (Succ n)
  Succ _ -> isZero n

data Pair = Pair Nat Nat

-- SpecConstr takes the pair apart. Each field becomes a logical argument.
left, right :: Pair %L -> Nat
left p = case p of
  Pair a b -> case a of
    Zero -> b
    Succ _ -> right p
right p = case p of
  Pair a b -> case b of
    Zero -> a
    Succ _ -> left p

data Counter = Counter Int Nat

-- A boxed integer field is not a valid logical argument on its own. The
-- specialised function must take the whole counter, or the integer in the box.
start, continue :: Counter %L -> Nat
start c = case c of
  Counter i n -> case i of
    I# 0# -> n
    _ -> case n of
      Zero -> Succ Zero
      Succ _ -> continue c
continue c = case c of
  Counter _ n -> case n of
    Succ (Succ _) -> n
    _ -> start c

size :: Nat -> Int
size Zero = 0
size (Succ k) = 1 + size k

main :: IO ()
main = do
  print (grow Zero, grow (Succ (Succ Zero)))
  print (size (left (Pair Zero (Succ (Succ Zero)))), size (left (Pair (Succ Zero) Zero)))
  print (size (start (Counter (I# 7#) Zero)), size (start (Counter (I# 7#) (Succ (Succ Zero)))), size (continue (Counter (I# 0#) (Succ Zero))))
  print (allTrue Zero [True, True, False], allTrue (Succ Zero) [True, False, True], allTrue Zero [])
  print (fire True [True], fire False [True])
