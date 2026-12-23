{-# LANGUAGE DependentTypes #-}
-- halfQ and halfP have no source table, because one equation calls error.
-- The export list exports the body of halfQ only.
module NativeBodyExportClosedProv (Nat (..), Vec (..), halfQ (..), halfP, vlen) where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Vec :: Type -> Nat -> Type where
  Nil  :: Vec a Zero
  (:>) :: a -> Vec a n -> Vec a (Succ n)
infixr 5 :>

halfQ :: Nat -> Nat
halfQ Zero = Zero
halfQ (Succ Zero) = error "odd"
halfQ (Succ (Succ n)) = Succ (halfQ n)

halfP :: Nat -> Nat
halfP Zero = Zero
halfP (Succ Zero) = error "odd"
halfP (Succ (Succ n)) = Succ (halfP n)

vlen :: Vec a n -> Int
vlen Nil = 0
vlen (_ :> t) = 1 + vlen t
