{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, MultiParamTypeClasses, NoListTuplePuns #-}
module NativePromoteClassMultiWrongLen where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil      = 0
vlen (_ :> xs) = 1 + vlen xs

class Measure m a where
  measure :: a -> Nat

data TagTwo = TagTwo

instance Measure TagTwo Bool where
  measure True  = S (S Z)
  measure False = S Z

f :: forall m a. Measure m a => foreach (x :: a) -> Vec (measure @m x) Char -> Int
f _ v = vlen v

wrong :: Int
wrong = f @TagTwo True ('a' :> VNil)
