{-# LANGUAGE DependentTypes #-}
module NativeBodyExportWarnProv (Nat (..), dec) where

data Nat = Zero | Succ Nat

dec :: Nat -> Nat
dec Zero = Zero
dec (Succ n) = n
