{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- The fields of a retained constructor stay subterms of the scrutinee when
-- the branch binds the equality t ~ 'Con k as. So -Wnon-total accepts the
-- structural recursion of these laws.
module RetainedRefineTotal where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

arity :: Nat -> Nat
arity Z = Z
arity (S k) = S (S k)

data Args (m :: Nat) (n :: Nat) where
  ANil  :: Args Z n
  ACons :: Tm n -> Args m n -> Args (S m) n

data Tm (n :: Nat) where
  Var :: Nat -> Tm n
  Con :: foreach (k :: Nat) -> Args (arity k) n -> Tm n

sizeTm :: forall {n :: Nat}. Tm n -> Nat
sizeTm (Var _) = S Z
sizeTm (Con _ as) = S (sizeArgs as)

sizeArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Nat
sizeArgs ANil = Z
sizeArgs (ACons t as) = plus (sizeTm t) (sizeArgs as)

shiftTm :: forall {n :: Nat}. Tm n -> Tm (S n)
shiftTm (Var x) = Var (S x)
shiftTm (Con k as) = Con k (shiftArgs as)

shiftArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Args m (S n)
shiftArgs ANil = ANil
shiftArgs (ACons t as) = ACons (shiftTm t) (shiftArgs as)

lawTm :: forall (n :: Nat). foreach (t :: Tm n) -> sizeTm (shiftTm t) :~: sizeTm t
lawTm t = case t of
  Var _ -> Refl
  Con _ as -> case lawArgs as of
    Refl -> Refl

lawArgs :: forall (m :: Nat) (n :: Nat). foreach (as :: Args m n)
        -> sizeArgs (shiftArgs as) :~: sizeArgs as
lawArgs as = case as of
  ANil -> Refl
  ACons t rest -> case lawTm t of
    Refl -> case lawArgs rest of
      Refl -> Refl

lawTmE :: forall (n :: Nat). foreach (t :: Tm n) -> sizeTm (shiftTm t) :~: sizeTm t
lawTmE (Var _) = Refl
lawTmE (Con _ as) = case lawArgsE as of
  Refl -> Refl

lawArgsE :: forall (m :: Nat) (n :: Nat). foreach (as :: Args m n)
         -> sizeArgs (shiftArgs as) :~: sizeArgs as
lawArgsE ANil = Refl
lawArgsE (ACons t rest) = case lawTmE t of
  Refl -> case lawArgsE rest of
    Refl -> Refl
