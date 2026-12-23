{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE TypeOperators #-}

module UninterpDepFunProv where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import Unsafe.Coerce (unsafeCoerce)

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Array (n :: Nat) (a :: Type) = MkArray

{-# NOINLINE fromVecArray #-}
fromVecArray :: foreach (n :: Nat) -> Vec n a -> Array n a
fromVecArray _ _ = unsafeCoerce MkArray

{-# NOINLINE tabulateArray #-}
tabulateArray :: foreach (n :: Nat) -> (Fin n -> a) -> Array n a
tabulateArray _ _ = unsafeCoerce MkArray

{-# NOINLINE replicateArray #-}
replicateArray :: foreach (n :: Nat) -> a -> Array n a
replicateArray _ _ = unsafeCoerce MkArray

{-# NOINLINE indexArray #-}
indexArray :: forall a. foreach (n :: Nat). Array n a -> Fin n -> a
indexArray _ _ = unsafeCoerce ()

{-# NOINLINE lookupVec #-}
lookupVec :: Vec n a -> Fin n -> a
lookupVec (VCons x _)  FZ     = x
lookupVec (VCons _ xs) (FS i) = lookupVec xs i

-- Mentioned in a same-module type so Prov.hi declares Prov.U:sameModArray.
{-# NOINLINE sameModArray #-}
sameModArray :: foreach (n :: Nat) -> a -> Array n a
sameModArray _ _ = unsafeCoerce MkArray

sameModRefl
  :: foreach (n :: Nat) -> foreach (x :: a)
  -> sameModArray n x :~: sameModArray n x
sameModRefl _ _ = Refl
