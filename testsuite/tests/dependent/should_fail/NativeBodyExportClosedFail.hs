{-# LANGUAGE DependentTypes #-}
-- The defining module exports halfP without its body, so a closed call of
-- halfP in a type does not run its code.
module NativeBodyExportClosedFail where

import NativeBodyExportClosedProv (Nat (..), Vec (..), halfP)

one :: Vec Bool (halfP (Succ (Succ Zero)))
one = True :> Nil
