{-# LANGUAGE DependentTypes #-}
-- Constructors for RetainedTeleSpecConstr.
module RetainedTeleSpecConstrDefs where
import Data.Kind (Type)
data Nat = Z | S Nat deriving (Show, Eq)
data Tag (n :: Nat) = MkTag
data Q (n :: Nat) (t :: Tag n) = MkQ
-- plain retained (pre-C1)
data R1 where
  MkR1 :: foreach (n :: Nat) -> Int -> R1
-- equality after the fields (B1)
data R2 (m :: Nat) where
  MkR2 :: foreach (n :: Nat) -> Int -> (m ~ S n) => R2 m
-- type binder between fields (IMPLEMENTATION-NOTES C1)
data R3 where
  MkR3 :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Int -> R3
-- required forall (a)
data R4 where
  MkR4 :: foreach (n :: Nat) -> forall (b :: Type) -> b -> Int -> R4
-- equality between fields (C1.1)
data R5 (m :: Nat) where
  MkR5 :: foreach (n :: Nat) -> (m ~ S n) => Int -> R5 m
