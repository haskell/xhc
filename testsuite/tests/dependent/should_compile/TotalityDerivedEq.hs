{-# LANGUAGE DependentTypes, StandaloneDeriving #-}

-- Derived Eq instances for multi-constructor datatypes, recursive datatypes,
-- and indexed GADTs must be verified total.
module TotalityDerivedEq where

data Choice = C0 | C1 Int | C2 Bool Int
  deriving Eq

data PairOrSingle = P1 Int | P2 Int Bool
  deriving Eq

data Peano = PZ | PS Peano
  deriving (Eq, Ord)

data Idx (n :: Peano) where
  IZ :: Idx ('PS n)
  IS :: Idx n -> Idx ('PS n)

deriving instance Eq (Idx n)

{-# TOTAL eqChoice #-}
eqChoice :: Choice -> Choice -> Bool
eqChoice a b = a == b

{-# TOTAL eqPairOrSingle #-}
eqPairOrSingle :: PairOrSingle -> PairOrSingle -> Bool
eqPairOrSingle a b = a == b

{-# TOTAL eqPeano #-}
eqPeano :: Peano -> Peano -> Bool
eqPeano a b = a == b

{-# TOTAL cmpPeano #-}
cmpPeano :: Peano -> Peano -> Ordering
cmpPeano a b = compare a b

{-# TOTAL eqIdx #-}
eqIdx :: Idx n -> Idx n -> Bool
eqIdx a b = a == b
