-- Roadmap card namespace-specified-imports: import items with the type and data namespace specifiers.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, ExplicitNamespaces #-}
module Main where

import GHC.Tuple (Unit)
import RoadmapNamespaceSpecifiedImportsLib (type (+++), type T, data MkT, data x)

y :: Int +++ Bool
y = Left x

main :: IO Unit
main = case MkT x of MkT n -> print n
