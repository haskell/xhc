{-# LANGUAGE DependentTypes #-}
-- The exported bodies of twice and both, and the instance method next, use
-- functions whose bodies are not exported: step here, and dec in
-- NativeBodyExportWarnProv. See Note [Exporting function bodies] in
-- GHC.Tc.Gen.SourceTable.
module NativeBodyExportWarn (Nat (..), twice (..), step, both (..), Step (..)) where

import NativeBodyExportWarnProv (Nat (..), dec)

step :: Nat -> Nat
step n = Succ n

twice :: Nat -> Nat
twice n = step (step n)

both :: Nat -> Nat
both n = dec (dec n)

class Step a where
  next :: a -> a

instance Step Nat where
  next = step
