{-# LANGUAGE DataKinds #-}

-- Compiled at -O1 so the wrapper inlines to the worker with universal args.
module GadtFixedIndexTeleMid (module GadtFixedIndexTeleDef, mkG, mkG2) where

import GadtFixedIndexTeleDef

mkG :: Nat -> Nat -> G STy Nat
mkG Z x = MkG Z x
mkG (S n) x = MkG n x

mkG2 :: Nat -> Nat -> G STy Nat
mkG2 Z x = MkG2 Z x
mkG2 (S n) x = MkG2 n x
