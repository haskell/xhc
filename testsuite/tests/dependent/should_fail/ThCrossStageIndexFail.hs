{-# LANGUAGE DataKinds, DependentTypes, GADTs, TemplateHaskell #-}
-- Verify that referencing an outer-stage retained index inside a typed
-- quotation's type signature is rejected as a staging error.
module ThCrossStageIndexFail where

import Language.Haskell.TH

data Nat = Z | S Nat

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

badCrossStage :: foreach (n :: Nat) -> Code Q Int
badCrossStage n = [|| let y :: Vec Int n -> Int; y _ = 0 in 0 ||]
