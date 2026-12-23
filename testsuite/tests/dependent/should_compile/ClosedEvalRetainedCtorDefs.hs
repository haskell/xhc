{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Definitions for ClosedEvalRetainedCtor: closed compile-time evaluation on a
-- constructor carrying a promotable retained witness.
module ClosedEvalRetainedCtorDefs (
    Nat (..),
    Fin (..),
    Expr (..),
    Decl (..),
    acceptsE (..),
    acceptsD (..),
) where

data Nat = Z | S Nat

data Fin (n :: Nat) where
    FZ :: Fin (S n)
    FS :: Fin n -> Fin (S n)

data Expr (n :: Nat) where
    EVar :: Fin n -> Expr n
    ELam :: Expr (S n) -> Expr n

data Decl where
    MkDecl :: foreach (k :: Nat) -> Expr k -> Decl

acceptsE :: Expr Z -> Bool
acceptsE (ELam (EVar FZ)) = True
acceptsE _ = False

acceptsD :: Decl -> Bool
acceptsD (MkDecl _ _) = True
