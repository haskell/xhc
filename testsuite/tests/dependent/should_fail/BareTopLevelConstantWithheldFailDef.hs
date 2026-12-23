{-# LANGUAGE DependentTypes #-}
module BareTopLevelConstantWithheldFailDef (Nat (..), secret) where

data Nat = Z | S Nat

secret :: Nat
secret = S (S Z)
