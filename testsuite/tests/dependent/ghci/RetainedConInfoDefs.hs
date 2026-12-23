{-# LANGUAGE DependentTypes #-}
module RetainedConInfoDefs where

import Data.Kind (Type)

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

-- Telescope binders between and after retained fields.
data Ix where
  MkIx :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Ix

data W where
  MkW :: foreach (n :: Nat) -> forall (b :: Type) -> b -> Int -> W

data E (m :: Nat) where
  MkE :: foreach (n :: Nat) -> (m ~ S n) => Int -> E m

data T2 (m :: Nat) where
  MkT2 :: foreach (n :: Nat) -> Int -> (m ~ S n) => T2 m
