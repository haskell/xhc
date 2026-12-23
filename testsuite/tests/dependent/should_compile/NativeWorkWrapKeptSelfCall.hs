{-# LANGUAGE DataKinds, DependentTypes, GADTs, NoListTuplePuns, TypeOperators #-}
-- | Regression test: worker/wrapper self-call rewriting for promoted foreach
-- indices must substitute non-trivial kept retained arguments (constructor
-- applications, source-table calls, and GADT-casted variables) directly rather
-- than let-binding them around the worker call.
module NativeWorkWrapKeptSelfCall where

import Data.Type.Equality ((:~:) (..))
import GHC.Types (List)

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

shift :: Nat -> Nat -> Nat
shift Z     x = S x
shift (S c) Z = Z
shift (S c) (S x) = S (shift c x)

mapShift :: Nat -> Vec Nat n -> Vec Nat n
mapShift _ VNil         = VNil
mapShift c (VCons x xs) = VCons (shift c x) (mapShift c xs)

lookupVec :: Fin n -> Vec a n -> a
lookupVec FZ     (VCons x _)  = x
lookupVec (FS i) (VCons _ xs) = lookupVec i xs

-- 1. Kept retained argument is a GADT-casted variable (rs |> co) while c is promoted.
lookupMapShift
  :: foreach (c :: Nat) (i :: Fin n) (xs :: Vec Nat n)
  -> lookupVec i (mapShift c xs) :~: shift c (lookupVec i xs)
lookupMapShift _ FZ     (VCons _ _)  = Refl
lookupMapShift c (FS i) (VCons _ xs) = lookupMapShift c i xs

bump :: Nat -> Nat
bump Z     = S Z
bump (S n) = S (bump n)

applyN :: Nat -> Nat -> Nat -> Nat -> Nat
applyN Z     _ s _ = s
applyN (S n) c s b = S (applyN n (S c) (bump s) b)

apply2 :: Nat -> Nat -> Nat
apply2 Z     s = s
apply2 (S n) s = S (apply2 n (bump s))

useS :: foreach (s :: Nat) -> s :~: s
useS Z     = Refl
useS (S n) = case useS n of Refl -> Refl

-- 2. Kept retained argument is a source-table call (bump s) while c and b are promoted.
applyWrap
  :: foreach (n :: Nat) (c :: Nat) (s :: Nat) (b :: Nat)
  -> applyN n c s b :~: apply2 n s
applyWrap Z     _ _ _ = Refl
applyWrap (S n) c s b = case useS s of
  Refl -> case applyWrap n (S c) (bump s) b of
    Refl -> Refl

insNat :: Nat -> Nat -> List Nat -> List Nat
insNat Z     v xs       = v : xs
insNat (S c) v []       = Z : insNat c v []
insNat (S c) v (x : xs) = x : insNat c v xs

nthNat :: List Nat -> Nat -> Nat
nthNat []       _     = Z
nthNat (x : _)  Z     = x
nthNat (_ : xs) (S i) = nthNat xs i

-- 3. Kept retained argument is a constructor application ([] @Nat) while v is promoted.
nthInsShift
  :: foreach (c :: Nat) (v :: Nat) (xs :: List Nat) (i :: Nat)
  -> nthNat (insNat c v xs) (shift c i) :~: nthNat xs i
nthInsShift Z     _ _        _     = Refl
nthInsShift (S _) _ []       Z     = Refl
nthInsShift (S c) v []       (S i) = nthInsShift c v [] i
nthInsShift (S _) _ (_ : _)  Z     = Refl
nthInsShift (S c) v (_ : xs) (S i) = nthInsShift c v xs i
