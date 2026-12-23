{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Definitions for ClosedEvalRetainedBinderFail.
module ClosedEvalRetainedBinderFailDefs (
    Nat (..),
    Fin (..),
    SNat (..),
    useFinSNat (..),
    useFinRet (..),
) where

data Nat = Z | S Nat

data Fin (n :: Nat) where
    FZ :: Fin (S n)
    FS :: Fin n -> Fin (S n)

data SNat (n :: Nat) where
    SZ :: SNat Z
    SS :: SNat n -> SNat (S n)

useFinSNat :: SNat n -> Fin (S n) -> Nat
useFinSNat SZ _ = Z
useFinSNat (SS _) FZ = Z
useFinSNat (SS n) (FS x) = S (useFinSNat n x)

useFinRet :: foreach (n :: Nat) -> Fin (S n) -> Nat
useFinRet Z _ = Z
useFinRet (S _) FZ = Z
useFinRet (S n) (FS x) = S (useFinRet n x)
