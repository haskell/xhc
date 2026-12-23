{-# LANGUAGE DependentTypes #-}
-- Congruence proves an equality between calls only from equal arguments.
module NativeRetainedGivenCongruenceFail where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

isZ :: Nat -> Bool
isZ Z = True
isZ (S _) = False

twoArg :: Nat -> Nat -> Bool
twoArg Z _ = True
twoArg (S _) _ = False

data Same (x :: Nat) (c :: Nat) where
  SameP :: Same c c

badResult :: foreach (x :: Nat) (c :: Nat) -> Same x c -> isZ x :~: isZ (S c)
badResult _ _ SameP = Refl

badSwapped :: foreach (x :: Nat) (c :: Nat) (y :: Nat) -> Same x c -> twoArg x y :~: twoArg y c
badSwapped _ _ _ SameP = Refl

data IsSucc (n :: Nat) where
  MkIsSucc :: IsSucc (S m)

badGadt :: foreach (n :: Nat) -> IsSucc n -> isZ n :~: True
badGadt _ MkIsSucc = Refl
