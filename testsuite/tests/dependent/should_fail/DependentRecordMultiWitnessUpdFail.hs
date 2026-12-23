{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
module DependentRecordMultiWitnessUpdFail where

import DependentRecordMultiWitnessProv

-- 1. Missing non-first witness in record construction.
badConNonFirst :: TagVec
badConNonFirst = MkTagVec { tvTag = True, tvVec = VNil }

-- 2. Missing second witness in multi-witness record construction.
badConMulti :: GridRec
badConMulti = MkGridRec { grTag = True, grRows = Z, grMid = 0, grGrid = GNil, grRow = VNil }

-- 3. Updating non-first witness without replacing its dependent payload.
badUpdNonFirst :: TagVec -> TagVec
badUpdNonFirst r = r { tvLen = Z }

-- 4. Updating first witness of multi-witness record without replacing grGrid and grRow.
badUpdRows :: GridRec -> GridRec
badUpdRows m = m { grRows = Z }

-- 5. Updating second witness of multi-witness record without replacing grGrid.
badUpdCols :: GridRec -> GridRec
badUpdCols m = m { grCols = Z }

-- 6. Updating both witnesses where only grCols is equal to receiver; grGrid & grRow still omitted.
badUpdPartialProof :: GridRec -> GridRec
badUpdPartialProof m = m { grCols = grCols m, grRows = Z }

-- 7. Updating witness of mixed non-first record without replacing mxVec.
badUpdMixed :: MixedNonFirst -> MixedNonFirst
badUpdMixed mx = mx { mxLen = Z }

-- 8. Out-of-order strict record pattern on dependent record.
badPatOrder :: TagVec -> Int
badPatOrder (MkTagVec { tvVec = VCons x _, tvLen = S _ }) = x
badPatOrder _ = 0
