{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module NativePromoteClassUncertified where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

class Size a where
  size :: a -> Nat

data Loop = Loop

instance Size Loop where
  size Loop = size Loop

g :: forall a. Size a => foreach (x :: a) -> Vec (size x) Char -> Int
g _ v = vlen v

stuck :: Int
stuck = g Loop ('c' :> VNil)
