{-# LANGUAGE DependentTypes #-}

-- Check that Typeable binding generation accepts a GADT index that promotes a
-- constructor with a promotable retained witness.
module PromotedRetainedGadtTypeable where

import Data.Kind (Type)

data Nat = Z | S Nat

data Ty (n :: Nat) where
    TVar :: Ty (S n)

data Decl where
    MkDecl :: foreach (k :: Nat) -> Ty k -> Decl

type P :: Decl -> Type
data P d where
    PMk :: P (MkDecl k t)
