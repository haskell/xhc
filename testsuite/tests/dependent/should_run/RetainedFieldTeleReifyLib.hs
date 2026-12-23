{-# LANGUAGE DependentTypes #-}
-- The provider of RetainedFieldTeleReify: constructors with telescope
-- binders between or after their retained fields.
module RetainedFieldTeleReifyLib where

import Data.Kind (Type)

data Nat = Z | S Nat

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

-- An invisible type binder between fields. Its kind mentions the field.
data Ix where
  MkIx :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Ix

-- A required type binder, then ordinary fields.
data W where
  MkW :: foreach (n :: Nat) -> forall (b :: Type) -> b -> (b -> String) -> W

data Box (n :: Nat) = MkBox

-- An equality between fields.
data E (m :: Nat) where
  MkE :: foreach (n :: Nat) -> (m ~ S n) => Box n -> E m

-- A required type binder and an equality after the fields.
data W3 (m :: Nat) where
  MkW3 :: foreach (n :: Nat) -> forall (b :: Type) -> b -> (m ~ n) => W3 m

-- Only an equality after the fields.
data T2 (m :: Nat) where
  MkT2 :: foreach (n :: Nat) -> Box n -> (m ~ S n) => T2 m

-- An ordinary field before the retained field and the type binder.
data F where
  MkF :: Int -> foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> F
