-- Roadmap card function-promotion: a top-level constant in a type unfolds, alone and under a function (constructor-only constants unfold, as local constructor lets do).
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapFunctionPromotionConstant where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data Nat = Z | S Nat

two :: Nat
two = S (S Z)

double :: Nat -> Nat
double Z = Z
double (S n) = S (S (double n))

p :: two :~: S (S Z)
p = Refl

q :: double two :~: S (S (S (S Z)))
q = Refl
