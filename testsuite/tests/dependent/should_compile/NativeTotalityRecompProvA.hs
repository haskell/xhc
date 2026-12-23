{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-totality #-}

module NativeTotalityRecompProv where

data Nat = Zero | Succ Nat

predN :: Nat -> Nat
predN Zero     = Zero
predN (Succ n) = n
