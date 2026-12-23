{-# LANGUAGE DependentTypes #-}
-- A closed call of halfQ runs its code, because the defining module exports
-- halfQ (..).
module Main (main) where

import GHC.Tuple (Unit)
import NativeBodyExportClosedProv (Nat (..), Vec (..), halfQ, vlen)

one :: Vec Bool (halfQ (Succ (Succ Zero)))
one = True :> Nil

main :: IO Unit
main = print (vlen one)
