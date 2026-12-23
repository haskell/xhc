{-# LANGUAGE DependentTypes #-}
-- A closed call of halfQ runs its code, but the import list imports halfQ
-- without (..). See Note [Exporting function bodies] in
-- GHC.Tc.Gen.SourceTable.
module NativeBodyImportWarnClosed where

import NativeBodyExportClosedProv (Nat (..), Vec (..), halfQ)

one :: Vec Bool (halfQ (Succ (Succ Zero)))
one = True :> Nil
