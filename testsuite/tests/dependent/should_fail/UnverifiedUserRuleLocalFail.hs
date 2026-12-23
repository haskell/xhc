{-# LANGUAGE DependentTypes, AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
module UnverifiedUserRuleLocalFail where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

double :: Nat -> Nat
double Z = Z
double (S n) = S (S (double n))

{-# RULES "double/bogus" forall n. double n = S (double n) #-}

p :: forall (n :: Nat). double (S n) :~: S (S (double n))
p = Refl
