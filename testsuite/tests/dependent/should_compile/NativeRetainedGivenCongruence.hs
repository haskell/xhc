{-# LANGUAGE DependentTypes #-}
-- A Given equality between two retained variables proves an equality
-- between two calls of a function with equations, by congruence.
module NativeRetainedGivenCongruence where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

isZ :: Nat -> Bool
isZ Z = True
isZ (S _) = False

predN :: Nat -> Nat
predN Z = Z
predN (S n) = n

twoArg :: Nat -> Nat -> Bool
twoArg Z _ = True
twoArg (S _) _ = False

data Same (x :: Nat) (c :: Nat) where
  SameP :: Same c c

okErased :: forall (x :: Nat) (c :: Nat). Same x c -> isZ x :~: isZ c
okErased SameP = Refl

okMixed :: forall (c :: Nat). foreach (x :: Nat) -> Same x c -> isZ x :~: isZ c
okMixed _ SameP = Refl

okRetained :: foreach (x :: Nat) (c :: Nat) -> Same x c -> isZ x :~: isZ c
okRetained _ _ SameP = Refl

okChained :: foreach (x :: Nat) (c :: Nat) (d :: Nat) -> Same x c -> Same c d -> isZ x :~: isZ d
okChained _ _ _ SameP SameP = Refl

okTwoArg :: foreach (x :: Nat) (c :: Nat) (y :: Nat) -> Same x c -> twoArg x y :~: twoArg c y
okTwoArg _ _ _ SameP = Refl

okNested :: foreach (x :: Nat) (c :: Nat) -> Same x c -> isZ (predN x) :~: isZ (predN c)
okNested _ _ SameP = Refl

data IsSucc (n :: Nat) where
  MkIsSucc :: IsSucc (S m)

-- A GADT match gives a Given that fixes the retained argument.
okGadt :: foreach (x :: Nat) -> IsSucc x -> isZ x :~: False
okGadt _ MkIsSucc = Refl
