{-# LANGUAGE DependentTypes, FlexibleContexts, NoListTuplePuns #-}
module NativePromoteClassGivenShadow where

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

instance Size Bool where
  size True = S Z
  size False = Z

g :: forall a. Size a => foreach (x :: a) -> Vec (size x) Char -> Int
g _ v = vlen v

shadow :: Size Bool => Int
shadow = g True ('c' :> VNil)
