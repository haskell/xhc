{-# LANGUAGE DependentTypes #-}
-- The type of tailOf uses the body of pr, but the import list imports pr
-- without (..). See Note [Exporting function bodies] in
-- GHC.Tc.Gen.SourceTable.
module NativeBodyImportWarn where

import NativeBodyExportProv (Nat (..), Vec (..), pr)

tailOf :: Vec a (Succ n) -> Vec a (pr (Succ n))
tailOf (_ :> t) = t
