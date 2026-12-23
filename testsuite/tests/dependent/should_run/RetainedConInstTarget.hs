{-# LANGUAGE DependentTypes #-}
-- The constructors that RetainedConInstApi inspects.
module RetainedConInstTarget where

import Data.Kind (Type)

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

data Vec (n :: Nat) (a :: Type) where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- No field type mentions the retained field.
data R1 where
  MkR1 :: foreach (n :: Nat) -> Int -> R1

-- An equality after the retained field. The field type does not mention z,
-- but the coercion type does.
data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n

-- A later field type mentions the retained field.
data D where
  MkD :: foreach (n :: Nat) -> Vec n Int -> D

-- A type binder after the retained field.
data R3 where
  MkR3 :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> R3
