{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
-- Regression test: data family instance patterns must reject promoted
-- retained constructor equalities that introduce pattern CoVars instead of
-- dropping pat_cvs into an ill-scoped CoAxiom.
module DataFamInstPromotedCoVarFail where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n

data family DF (m :: Nat) (n :: Nat) (p :: Cmp m n)
data instance DF m n ('LTNat z) = MkDF
