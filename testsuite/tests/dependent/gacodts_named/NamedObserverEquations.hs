{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GAcoDTs #-}

module NamedObserverEquations where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

data Stream a where
  Cons :: a -> Stream a -> Stream a
  headS :: Stream a -> a
  tailS :: Stream a -> Stream a

nthS :: Nat -> Stream a -> a
nthS Zero xs = headS xs
nthS (Succ n) xs = nthS n (tailS xs)

nthZero :: forall {a}. forall (xs :: Stream a) -> nthS Zero xs :~: headS xs
nthZero _ = Refl

nthSucc :: forall {a}. forall (n :: Nat) (xs :: Stream a) ->
  nthS (Succ n) xs :~: nthS n (tailS xs)
nthSucc _ _ = Refl
