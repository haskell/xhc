{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
-- Regression test: CSE merges compareNat with derived Ord compare at -O1/-O2.
-- Post-Simplifier verification must follow the forward CSE alias and preserve
-- T:compareNat, and CSE must not substitute compareNat to $fOrdNat_$ccompare
-- inside retained dependent operands.
module CseSourceTableCompareNatLib
  ( Nat(..)
  , compareNat(..)
  , OrdTag(..)
  , mkOrdTag
  , useCompare
  ) where

data Nat
  = Zero
  | Succ Nat
  deriving (Eq, Ord, Show)

compareNat :: Nat -> Nat -> Ordering
compareNat Zero Zero = EQ
compareNat Zero (Succ _) = LT
compareNat (Succ _) Zero = GT
compareNat (Succ m) (Succ n) = compareNat m n

data OrdTag (o :: Ordering) where
  MkOrdTag :: OrdTag o

mkOrdTag :: foreach (o :: Ordering) -> OrdTag o
mkOrdTag _ = MkOrdTag

useCompare :: foreach (m :: Nat) -> foreach (n :: Nat) -> OrdTag (compareNat m n)
useCompare m n = mkOrdTag (compareNat m n)
