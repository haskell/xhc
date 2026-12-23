{-# LANGUAGE DependentTypes #-}
-- A module without an export list exports all its bodies, so it gives no
-- warning, also for a call of an imported function without a body.
module NativeBodyExportWarnNoList where

import NativeBodyExportWarnProv (Nat (..), dec)

step :: Nat -> Nat
step n = Succ n

both :: Nat -> Nat
both n = dec (step n)
