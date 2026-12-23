{-# LANGUAGE DependentTypes #-}
-- tf is exported, so its equations are visible in this module.
module Main where

import GHC.Tuple (Unit)
import NativeLargeElimPartialExportProv

u :: tf MkT
u = 5

main :: IO Unit
main = if u == 5 then putStrLn "ok" else putStrLn "bad"
