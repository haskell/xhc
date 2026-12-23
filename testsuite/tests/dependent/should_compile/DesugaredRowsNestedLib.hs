{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Indexed functions that call a helper on a field with a computed index.
-- No type in this module uses them. The Simplifier inlines the helper, so
-- the rows come from desugared Core.
module DesugaredRowsNestedLib where

data Nat = Z | S Nat

arity :: Nat -> Nat
arity Z = Z
arity (S k) = S (S k)

data Args (m :: Nat) (n :: Nat) where
  ANil  :: Args Z n
  ACons :: Tm n -> Args m n -> Args (S m) n

data Tm (n :: Nat) where
  Var :: Nat -> Tm n
  Con :: foreach (k :: Nat) -> Args (arity k) n -> Tm n

isNilArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Bool
isNilArgs ANil = True
isNilArgs (ACons _ _) = False

isNullary2 :: forall {n :: Nat}. Tm n -> Bool
isNullary2 (Var _) = False
isNullary2 (Con _ as) = isNilArgs as

sizeArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Nat
sizeArgs ANil = Z
sizeArgs (ACons _ _) = S Z

sizeTm2 :: forall {n :: Nat}. Tm n -> Nat
sizeTm2 (Var _) = Z
sizeTm2 (Con _ as) = sizeArgs as
