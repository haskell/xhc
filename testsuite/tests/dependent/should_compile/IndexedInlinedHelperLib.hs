{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- At -O1 the simplifier inlines a small helper into a constructor field of
-- the caller, as in `S (case u of ...)`. The caller must keep its table.
module IndexedInlinedHelperLib
  ( Nat (..), arity (..)
  , U (..), T (..), sizeU (..), sizeT (..)
  , Args (..), Tm (..), sizeArgs (..), sizeTm (..)
  ) where

data Nat = Z | S Nat

-- The scrutinee of the inlined case has a type-variable index.
data U (n :: Nat) where
  UA :: U n
  UB :: Nat -> U n

data T (n :: Nat) where
  TA :: Nat -> T n
  TB :: U n -> T n

sizeU :: forall {n :: Nat}. U n -> Nat
sizeU UA = Z
sizeU (UB _) = S Z

sizeT :: forall {n :: Nat}. T n -> Nat
sizeT (TA _) = Z
sizeT (TB u) = S (sizeU u)

-- The scrutinee of the inlined case has a computed index, arity k.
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
sizeArgs ANil = Z
sizeArgs (ACons _ _) = S Z

sizeTm :: forall {n :: Nat}. Tm n -> Nat
sizeTm (Var _) = Z
sizeTm (Con _ as) = S (sizeArgs as)
