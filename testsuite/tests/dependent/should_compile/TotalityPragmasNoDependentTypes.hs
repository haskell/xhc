-- Without DependentTypes, GHC does not know TOTAL or PARTIAL pragmas.
module TotalityPragmasNoDependentTypes where

{-# TOTAL ok #-}
ok :: Int -> Int
ok x = x

{-# PARTIAL spin #-}
spin :: Int -> Int
spin x = spin x
