{-# LANGUAGE DependentTypes #-}
module BareTopLevelConstantImportedDef
  ( Nat (..)
  , two (..)
  , double (..)
  , secret
  ) where

data Nat = Z | S Nat

two :: Nat
two = S (S Z)

double :: Nat -> Nat
double Z = Z
double (S n) = S (S (double n))

secret :: Nat
secret = S (S Z)
