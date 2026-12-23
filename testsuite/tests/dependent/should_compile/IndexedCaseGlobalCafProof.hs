{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
-- Regression test: SimpleOpt beta-reducing a retained function applied to an
-- imported top-level GADT CAF produces a proof-bearing case whose scrutinee is
-- a global named opaque Id. isNativeCaseValueIndex must accept such Ids so
-- Core Lint and IfaceToCore validate the indexed constructor proof.
module IndexedCaseGlobalCafProof (testIdTerm, testIdTermAlias) where

import IndexedCaseGlobalCafProofProv

checkLam :: foreach (t :: UTerm Z) -> Maybe (IsLam t)
checkLam t = case t of
  UVar x   -> case x of {}
  ULam _   -> Just MkIsLam
  UApp _ _ -> Nothing

testIdTerm :: Bool
testIdTerm = case checkLam idTerm of
  Just MkIsLam -> True
  Nothing      -> False

testIdTermAlias :: Bool
testIdTermAlias = case checkLam idTermAlias of
  Just MkIsLam -> True
  Nothing      -> False
