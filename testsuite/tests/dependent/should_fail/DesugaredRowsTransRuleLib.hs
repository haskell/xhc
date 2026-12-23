{-# LANGUAGE DependentTypes #-}

-- Certified helpers with a two-hop dependency chain: sizeArgs -> outer -> inner.
module DesugaredRowsTransRuleLib where

data Nat = Z | S Nat

inner :: Nat -> Nat
inner Z = S Z
inner (S k) = S (inner k)

outer :: Nat -> Nat
outer Z = inner Z
outer (S k) = outer k

arity :: Nat -> Nat
arity Z = Z
arity (S k) = S (S k)

data Args (m :: Nat) (n :: Nat) where
  ANil  :: Args Z n
  ACons :: Tm n -> Args m n -> Args (S m) n

data Tm (n :: Nat) where
  Var :: Nat -> Tm n
  Con :: foreach (k :: Nat) -> Args (arity k) n -> Tm n

sizeArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Nat
sizeArgs ANil = outer Z
sizeArgs (ACons _ _) = outer (S Z)
