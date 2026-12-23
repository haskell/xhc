{-# LANGUAGE DependentTypes #-}

-- Check that SpecConstr preserves closed and type-variable-indexed GADT
-- coercion arguments and generates Core/STG-Lint-clean specialisations.
module SpecConstrGadtCoercionLint (iterWindow, sumSucc) where

import Data.Kind (Type)
import Prelude (Int, (+), (-))

data Nat = Z | S Nat

type Vec :: Type -> Nat -> Type
data Vec a n where
  VNil  :: Vec a Z
  VCons :: !a -> !(Vec a n) -> Vec a (S n)

type N4 = S (S (S (S Z)))

stepWindow :: Vec Int N4 -> Vec Int N4
stepWindow (VCons a (VCons b (VCons c (VCons d VNil)))) =
  VCons b (VCons c (VCons d (VCons (a + b + c + d) VNil)))

iterWindow :: Int -> Vec Int N4 -> Vec Int N4
iterWindow 0 w = w
iterWindow k w = iterWindow (k - 1) (stepWindow w)

sumSucc :: Int -> Vec Int (S n) -> Int
sumSucc 0 (VCons x _) = x
sumSucc k (VCons x xs) = sumSucc (k - 1) (VCons (x + 1) xs)
