{-# LANGUAGE DependentTypes #-}
-- The test changes the export item of half in the defining module. This
-- module must then compile again, also through the re-exporting module.
module NativeBodyExportRecompClient where

import NativeBodyExportReexport (Nat (..), Vec (..), half (..))

v :: Vec Bool (half (Succ (Succ Zero)))
v = True :> Nil
