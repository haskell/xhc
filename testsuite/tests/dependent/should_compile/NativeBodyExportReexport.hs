{-# LANGUAGE DependentTypes #-}
-- A re-export does not change which bodies the defining module publishes.
module NativeBodyExportReexport (module NativeBodyExportProv, twice (..)) where

import NativeBodyExportProv

twice :: Nat -> Nat
twice Zero = Zero
twice (Succ n) = Succ (Succ (twice n))
