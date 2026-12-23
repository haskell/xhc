{-# LANGUAGE DependentTypes #-}
-- A module without an export list exports all bodies.
module NativeBodyExportNoList where

import NativeBodyExportProv (Nat (..))

dec :: Nat -> Nat
dec Zero = Zero
dec (Succ n) = n
