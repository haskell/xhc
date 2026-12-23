{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, MultiParamTypeClasses, NoListTuplePuns #-}
module NativePromoteClassMultiAmbig where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

class Measure m a where
  measure :: a -> Nat

ambig :: forall m1 m2 a. (Measure m1 a, Measure m2 a) => foreach (x :: a) -> Vec (measure x) Char -> Int
ambig _ _ = 0
