{-# LANGUAGE Haskell2010 #-}
-- The defining module exports only the type of half, so a Haskell2010
-- importer does not reduce half (Succ (Succ Zero)) either.
module NativeBodyExportH2010Fail where

import NativeBodyExportProv (halfVec, onlyOne)

bad :: Int
bad = onlyOne halfVec
