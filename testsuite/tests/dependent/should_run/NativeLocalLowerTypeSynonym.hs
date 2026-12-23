{-# LANGUAGE DependentTypes #-}
module Main where

import GHC.Tuple (Unit)

-- Draft proposal #523 allows a lower-case local type synonym without
-- parameters, `type b = ty`, in a let or where block, and an upper-case
-- binder without parameters in a type-level let.

twice :: Int -> Int
twice n = double n
  where
    type t = Int
    -- t refers to the synonym, so this signature is not polymorphic.
    double :: t -> t
    double x = x * 2

upper :: let F = Int in F -> F
upper n = n + 1

main :: IO Unit
main = do
  let type b = Int
      inc :: b -> b
      inc x = x + 1
  print (inc 41, (3 :: b) == 3)
  print ((\(y :: b) -> y * 10) 4)
  print (twice 21, upper 1)
