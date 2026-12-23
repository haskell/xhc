{-# LANGUAGE DependentTypes #-}
-- Ill-typed promotions of constructors with post-field equality constraints
-- must fail to typecheck when the equality cannot be satisfied.
module DependentPromoteRetainedTeleFail where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n

data Framed (n :: Nat) where
  Framed :: foreach (k :: Nat) -> (n ~ S k) => Vec n Bool -> Framed n

-- Z ~/~ plus (S Z) (S Z)
type BadLT = ('LTNat 'Z :: Cmp (S Z) Z)

-- Z ~/~ S Z
type BadFramed = ('Framed 'Z 'VNil :: Framed Z)
