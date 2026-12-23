{-# LANGUAGE DependentTypes #-}
-- A recursive call must not give a new value to a parameter that the row
-- matches with a constructor pattern. Here the first argument grows.
module NativeIndexedScrutinisedArgFail where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Ty (n :: Nat) where
  Var :: Ty n
  Arr :: Ty n -> Ty n -> Ty n
  All :: Ty (S n) -> Ty n

grow :: Nat -> Ty n -> Nat
grow Z Var = Z
grow Z (Arr _ b) = grow Z b
grow Z (All b) = grow (S Z) b
grow (S m) Var = m
grow (S m) (Arr _ b) = grow (S m) b
grow (S m) (All b) = grow (S (S m)) b

useGrow :: foreach (t :: Ty (S Z)) -> grow Z (All t :: Ty Z) :~: grow (S Z) t
useGrow _ = Refl
