{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
module UnverifiedUserRuleTransitiveFail where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

g :: Nat -> Nat
g Z = Z
g (S n) = S (S (g n))

f :: Nat -> Nat
f n = g n

-- Sound redirect to g (f n normalizes to g n), except g itself has an unsound rule below.
{-# RULES "f/g" forall n. f n = g n #-}
{-# RULES "g/bogus" forall n. g n = Z #-}

p :: f (S Z) :~: S (S Z)
p = Refl
