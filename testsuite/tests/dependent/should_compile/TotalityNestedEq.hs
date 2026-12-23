{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

module TotalityNestedEq where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (Matchability, U)

data Void

-- Contradictory equalities on the same unmatchable application.
{-# TOTAL nestedForeach #-}
nestedForeach :: forall {a} (eq :: a %U -> a %U -> Bool).
  foreach (x :: a) -> eq x x :~: True -> eq x x :~: False -> Void
nestedForeach _ p q = case p of Refl -> case q of {}

{-# TOTAL nestedForall #-}
nestedForall :: forall {a} (eq :: a %U -> a %U -> Bool) (x :: a).
  eq x x :~: True -> eq x x :~: False -> Void
nestedForall p q = case p of Refl -> case q of {}

{-# TOTAL nestedSwap #-}
nestedSwap :: forall {a} (eq :: a %U -> a %U -> Bool).
  foreach (x :: a) -> True :~: eq x x -> eq x x :~: False -> Void
nestedSwap _ p q = case p of Refl -> case q of {}

{-# TOTAL nestedPolyMatch #-}
nestedPolyMatch :: forall {a} (m :: Matchability) (eq :: a %m -> a %m -> Bool) (x :: a).
  eq x x :~: True -> eq x x :~: False -> Void
nestedPolyMatch p q = case p of Refl -> case q of {}

-- Retained function application (TermAppTy) with contradictory equalities.
{-# TOTAL nestedRetainedCall #-}
nestedRetainedCall :: forall {a}.
  foreach (eq :: a -> a -> Bool) -> foreach (x :: a) ->
  eq x x :~: True -> eq x x :~: False -> Void
nestedRetainedCall _ _ p q = case p of Refl -> case q of {}

-- Class method application (ClassAppTy) with contradictory equalities.
class Pred a where
  check :: a -> Bool

{-# TOTAL nestedClassCall #-}
nestedClassCall :: forall {a}. Pred a =>
  foreach (x :: a) -> check @a x :~: True -> check @a x :~: False -> Void
nestedClassCall _ p q = case p of Refl -> case q of {}

-- Variable equality aligns two applications before interaction.
{-# TOTAL nestedWithVarEq #-}
nestedWithVarEq :: forall {a} (eq :: a %U -> a %U -> Bool) (x :: a) (y :: a).
  x :~: y -> eq x x :~: True -> eq y y :~: False -> Void
nestedWithVarEq Refl p q = case p of Refl -> case q of {}

-- Non-contradictory interaction decomposes shared generative constructors.
{-# TOTAL nestedJustExtract #-}
nestedJustExtract :: forall {a} {b} (f :: a %U -> Maybe b) (x :: a) (u :: b) (v :: b).
  f x :~: Just u -> f x :~: Just v -> u :~: v
nestedJustExtract Refl Refl = Refl

{-# TOTAL nestedJustNothing #-}
nestedJustNothing :: forall {a} {b} (f :: a %U -> Maybe b) (x :: a) (u :: b).
  f x :~: Just u -> f x :~: Nothing -> Void
nestedJustNothing p q = case p of Refl -> case q of {}

-- Full finite-observation table pattern with nested equality elimination.
data Member :: a -> [a] -> Type where
  Here :: Member x (x ': xs)
  There :: Member x xs -> Member x (y ': xs)

data Zero (f :: a %U -> Bool) :: [a] -> Type where
  End :: Zero f '[]
  Skip :: forall {a} {f :: a %U -> Bool} {x} {xs}.
    f x :~: False -> Zero f xs -> Zero f (x ': xs)

type Determines (xs :: [a]) =
  forall (f :: a %U -> Bool). Zero f xs -> foreach (x :: a) -> f x :~: False

{-# TOTAL search #-}
search :: forall {a} (eq :: a %U -> a %U -> Bool).
  (foreach (x :: a) -> foreach (y :: a) -> Either (eq x y :~: False) (x :~: y)) ->
  foreach (x :: a) -> foreach (xs :: [a]) -> Either (Zero (eq x) xs) (Member x xs)
search _ _ [] = Left End
search decide x (y : ys) = case decide x y of
  Right Refl -> Right Here
  Left no -> case search @eq decide x ys of
    Left rest -> Left (Skip no rest)
    Right hit -> Right (There hit)

{-# TOTAL exhaustive #-}
exhaustive :: forall {a} (eq :: a %U -> a %U -> Bool).
  (foreach (x :: a) -> eq x x :~: True) ->
  (foreach (x :: a) -> foreach (y :: a) -> Either (eq x y :~: False) (x :~: y)) ->
  foreach (xs :: [a]) -> Determines xs -> foreach (x :: a) -> Member x xs
exhaustive refl decide xs force x = case search @eq decide x xs of
  Right hit -> hit
  Left zeros -> case refl x of Refl -> case force @(eq x) zeros x of {}

-- Termination control: cyclic opaque-application right-hand sides must terminate.
{-# TOTAL cyclicTermination #-}
cyclicTermination :: forall (f :: Type %U -> Type) (g :: Type %U -> Type) (h :: Type %U -> Type) x y z.
  f x :~: Maybe (Maybe (g y)) ->
  g y :~: Maybe (Maybe (h z)) ->
  h z :~: Maybe (Maybe (f x)) ->
  f x :~: Maybe (h z) ->
  Bool
cyclicTermination Refl Refl Refl Refl = True

-- Termination control: retained variables equal to the same opaque call do not loop.
{-# TOTAL retainedVarDisjoint #-}
retainedVarDisjoint :: forall (f :: Bool %U -> Bool) (x :: Bool).
  foreach (v :: Bool) -> foreach (w :: Bool) ->
  v :~: f x -> w :~: f x -> Bool
retainedVarDisjoint _ _ Refl Refl = True
