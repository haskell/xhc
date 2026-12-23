{-# LANGUAGE DependentTypes #-}
module NativeBodyImportWarnProv (Nat (..), Vec (..), pr (..), twice (..)) where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Vec :: Type -> Nat -> Type where
  Nil  :: Vec a Zero
  (:>) :: a -> Vec a n -> Vec a (Succ n)
infixr 5 :>

pr :: Nat -> Nat
pr Zero = Zero
pr (Succ n) = n

twice :: Nat -> Nat
twice n = pr (pr n)
