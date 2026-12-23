-- Roadmap card no-list-or-tuple-puns: List, Tuple2 and Unit in types under NoListTuplePuns.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import GHC.Tuple (Tuple2, Unit)
import GHC.Types (List)

f :: List Int -> Tuple2 Int Bool
f xs = (length xs, True)

u :: Unit
u = ()

main :: IO Unit
main = print (f [1, 2, 3])
