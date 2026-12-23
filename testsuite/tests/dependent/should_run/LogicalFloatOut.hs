{-# LANGUAGE DependentTypes, LogicalTypes #-}

-- Full laziness moves the closed logical arguments below out of recursive
-- functions. Core Lint must still find the evidence for them after that pass.
module Main (main) where

data Nat = Zero | Succ Nat

isEven :: Nat %L -> Bool
isEven n = even_ n
  where
    even_ :: Nat -> Bool
    even_ Zero = True
    even_ (Succ k) = not (even_ k)
{-# NOINLINE isEven #-}

-- One recursive function.
total :: Int -> Int -> Int
total 0 acc = acc
total i acc = total (i - 1) (if isEven (Succ (Succ Zero)) then acc + 1 else acc)
{-# NOINLINE total #-}

-- Two mutually recursive functions that share a part of their arguments.
ping, pong :: Int -> [Bool]
ping 0 = []
ping i = isEven (Succ (Succ (Succ Zero))) : pong (i - 1)
pong 0 = []
pong i = isEven (Succ (Succ Zero)) : ping (i - 1)
{-# NOINLINE ping #-}
{-# NOINLINE pong #-}

-- This float depends on the group, so it must stay inside.
looped :: Int -> [Int]
looped 0 = [1]
looped i = if isEven (Succ Zero) then [] else i : take 2 (looped 0)
{-# NOINLINE looped #-}

-- A local loop. This argument uses the logical argument of the outer function, so
-- it moves to the level of the loop and not to the top level.
evenNext :: Nat %L -> Bool
evenNext n = go 10
  where
    go :: Int -> Bool
    go 0 = not (isEven n)
    go i = if isEven (Succ n) then go (i - 1) else False
{-# NOINLINE evenNext #-}

main :: IO ()
main = do
  print (total 10 0)
  print (ping 4)
  print (looped 3)
  print (evenNext Zero, evenNext (Succ Zero))
