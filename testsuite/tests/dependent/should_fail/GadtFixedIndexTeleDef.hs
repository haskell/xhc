{-# LANGUAGE DependentTypes, RankNTypes #-}

-- A GADT constructor with a post-field telescope binder.
module GadtFixedIndexTeleDef (Nat (..), Sort (..), G (..)) where

import Data.Kind (Type)

data Nat = Z | S Nat

data Sort = STy | SE

data G (s :: Sort) (a :: Type) where
  MkG :: Nat -> forall (a :: Type). Nat -> G STy a
  MkG2 :: Nat -> forall (a :: Type). a -> G STy a
