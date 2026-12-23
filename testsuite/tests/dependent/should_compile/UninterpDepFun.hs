{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module UninterpDepFun where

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

{-# NOINLINE interleavedArr #-}
interleavedArr :: foreach (n :: Nat) -> forall a. Vec n a -> Array n a
interleavedArr _ _ = unsafeCoerce MkArray

{-# NOINLINE nestedDep #-}
nestedDep :: foreach (n :: Nat) -> foreach (i :: Fin n) -> Array n a -> a
nestedDep _ _ _ = unsafeCoerce ()

fromVecRefl
  :: foreach (n :: Nat) -> foreach (v :: Vec n a)
  -> fromVecArray n v :~: fromVecArray n v
fromVecRefl _ _ = Refl

fromVecExplicitTyArg
  :: foreach (n :: Nat) -> foreach (v :: Vec n Int)
  -> fromVecArray @Int n v :~: fromVecArray n v
fromVecExplicitTyArg _ _ = Refl

tabulateRefl
  :: foreach (n :: Nat) -> foreach (f :: Fin n -> a)
  -> tabulateArray n f :~: tabulateArray n f
tabulateRefl _ _ = Refl

replicateRefl
  :: foreach (n :: Nat) -> foreach (x :: a)
  -> replicateArray n x :~: replicateArray n x
replicateRefl _ _ = Refl

indexFromVecAxiom
  :: foreach (n :: Nat) -> foreach (v :: Vec n a) -> foreach (i :: Fin n)
  -> indexArray (fromVecArray n v) i :~: lookupVec v i
indexFromVecAxiom _ _ _ = unsafeCoerce Refl

interleavedRefl
  :: foreach (n :: Nat) -> foreach (v :: Vec n Int)
  -> interleavedArr n @Int v :~: interleavedArr n v
interleavedRefl _ _ = Refl

nestedDepRefl
  :: foreach (n :: Nat) -> foreach (i :: Fin n) -> foreach (arr :: Array n a)
  -> nestedDep n i arr :~: nestedDep n i arr
nestedDepRefl _ _ _ = Refl
