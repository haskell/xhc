{-# LANGUAGE DependentTypes #-}
-- An equality context after a retained field. The match supplies the
-- equality, and the construction solves it.
module RetainedFieldEqCmpB where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data P (n :: Nat) = P

data CmpB (m :: Nat) (n :: Nat) where
  LTNatB :: foreach (z :: Nat) -> (n ~ plus m (S z)) => CmpB m n

withGap :: CmpB m n -> (foreach (j :: Nat) -> P (plus m (S j)) -> r) -> P n -> r
withGap (LTNatB z) k p = k z p

oneTwo :: CmpB (S Z) (S (S (S Z)))
oneTwo = LTNatB (S Z)

grow :: foreach (z :: Nat) -> CmpB m (plus m (S z))
grow z = LTNatB z

-- Synonyms in the result and in the context. CmpDS is in the same
-- recursive group as CmpD.
type CmpDS = CmpD
type Gap m z = plus m (S z)

data CmpC (m :: Nat) (n :: Nat) where
  LTNatC :: foreach (z :: Nat) -> (n ~ Gap m z) => CmpC m n

data CmpD (m :: Nat) (n :: Nat) where
  LTNatD :: foreach (z :: Nat) -> (n ~ plus m (S z)) => CmpDS m n

withGapC :: CmpC m n -> (foreach (j :: Nat) -> P (plus m (S j)) -> r) -> P n -> r
withGapC (LTNatC z) k p = k z p
