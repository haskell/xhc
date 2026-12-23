-- Roadmap card homogeneous-equality: the Core equality (~#) is homogeneous: one kind binder and two types (GHC #17368).
-- This works now; the test guards it.
{-# LANGUAGE Haskell2010 #-}
module Main where

import GHC.Builtin.WiredIn.Prim (eqPrimTyCon)
import GHC.Core.TyCon (tyConArity)

-- A homogeneous (~#) has the kind forall k. k -> k -> ..., so its arity is 3.
-- The heterogeneous (~#) has the kind forall k1 k2. k1 -> k2 -> ..., arity 4.
main :: IO ()
main = putStrLn (if tyConArity eqPrimTyCon == 3 then "homogeneous" else "heterogeneous")
