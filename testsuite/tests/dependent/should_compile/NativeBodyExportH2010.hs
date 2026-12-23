{-# LANGUAGE Haskell2010 #-}
-- A Haskell2010 importer reduces pr, because the defining module exports
-- pr (..).
module NativeBodyExportH2010 where

import NativeBodyExportProv (prVec, onlyOne, halfVec)

ok :: Int
ok = onlyOne prVec

-- At -O1 the unfolding of halfVec casts by the axiom of half. The defining
-- module withholds the equations of half, but the axiom stays loadable.
forced :: Int
forced = halfVec `seq` 1
