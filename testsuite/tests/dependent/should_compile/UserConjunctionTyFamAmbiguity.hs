{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- Regression test: a user-defined type family (/\) must not be misclassified
-- as GHC.Exists.(/\) during ambiguity checking in tcSubTypeAmbiguity.
module UserConjunctionTyFamAmbiguity where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

type family (/\) (a :: Type) (b :: Type) :: Type
type instance Int /\ Bool = Char

repChar :: foreach (n :: Nat) -> (Int /\ Bool) -> Vec n Char
repChar Z     _ = VNil
repChar (S k) c = VCons c (repChar k c)
