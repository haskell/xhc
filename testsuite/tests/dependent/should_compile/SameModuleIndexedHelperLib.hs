{-# LANGUAGE DependentTypes #-}

-- Library helper for SameModuleIndexedHelper.
module SameModuleIndexedHelperLib (
    Nat (..),
    addSImp (..),
) where

data Nat = Z | S Nat

addSImp :: Nat -> Nat
addSImp x = S x
