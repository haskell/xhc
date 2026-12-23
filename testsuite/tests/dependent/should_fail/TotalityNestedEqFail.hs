{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

module TotalityNestedEqFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

-- Equal right-hand sides remain satisfiable.
{-# TOTAL sameRhs #-}
sameRhs :: forall {a} (eq :: a %U -> a %U -> Bool) (x :: a).
  eq x x :~: True -> eq x x :~: True -> Bool
sameRhs p q = case p of Refl -> case q of {}

-- Distinct arguments need not produce equal results.
{-# TOTAL diffArg #-}
diffArg :: forall {a} (eq :: a %U -> a %U -> Bool) (x :: a) (y :: a).
  eq x x :~: True -> eq x y :~: False -> Bool
diffArg p q = case p of Refl -> case q of {}

-- Distinct functions on the same argument need not agree.
{-# TOTAL diffFun #-}
diffFun :: forall {a} (f :: a %U -> Bool) (g :: a %U -> Bool) (x :: a).
  f x :~: True -> g x :~: False -> Bool
diffFun p q = case p of Refl -> case q of {}

-- An unconstrained type variable can equal True.
{-# TOTAL varRhs #-}
varRhs :: forall {a} (eq :: a %U -> a %U -> Bool) (x :: a) (b :: Bool).
  eq x x :~: True -> eq x x :~: b -> Bool
varRhs p q = case p of Refl -> case q of {}

-- A single unmatchable occurs equality remains reachable.
{-# TOTAL singleUnmatchable #-}
singleUnmatchable :: forall (f :: Type %U -> Type) a. f a :~: a -> Bool
singleUnmatchable p = case p of {}
