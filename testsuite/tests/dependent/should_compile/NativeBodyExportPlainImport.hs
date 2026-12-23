{-# LANGUAGE DependentTypes #-}
-- An import list cannot remove a body that the defining module publishes.
-- NativeBodyImportWarn checks the warning that this import gets.
module NativeBodyExportPlainImport where

import NativeBodyExportProv (Nat (..), Vec (..), pr)

dropOne :: Vec a (Succ n) -> Vec a (pr (Succ n))
dropOne (_ :> t) = t
