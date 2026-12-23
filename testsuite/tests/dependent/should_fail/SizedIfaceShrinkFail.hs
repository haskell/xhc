{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications #-}
module SizedIfaceShrinkFail where

import GHC.Size
import SizedIfaceProvider

-- Cross-module SizeSub# must still reject wrong-direction casts using
-- persisted SizeVariance and DataFixpoint from SizedIfaceProvider.hi.
badImportedShrink :: forall (i :: Size) (j :: Size) a. (j <=# i) => SList i a -> SList j a
badImportedShrink = coerceSize

badImportedWiden :: forall (i :: Size) (j :: Size) a. (i <=# j) => Stream i a -> Stream j a
badImportedWiden = coerceSize
