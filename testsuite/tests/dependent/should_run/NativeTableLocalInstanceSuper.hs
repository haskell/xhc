{-# LANGUAGE DependentTypes, StandaloneDeriving #-}
-- Deriving Ord for T needs the superclass instance Eq T. A standalone
-- deriving declaration gives that instance in the rest group, so GHC derives
-- Ord T in the last batch too.
module Main where

data T = A | B deriving Ord
deriving instance Eq T

rank :: T -> Int
rank A = 0
rank _ = 1

main = print (rank B) >> print (compare A B)
