-- Roadmap card whitespace-sensitive-operators: prefix occurrences: a bang pattern !x, a lazy pattern ~x, a negation -x, and an infix operator ~~.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, BangPatterns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

f :: Int -> Int
f !y = y

g :: Int -> Int
g ~_ = 7

(~~) :: Int -> Int -> Int
a ~~ b = a + b

main :: IO Unit
main = do
  let y = 3 :: Int
  print (f 1)
  print (-y)
  print (- y)
  print (g undefined)
  print (y ~~ 1)
