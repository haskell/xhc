-- Roadmap card universal-promotion: term-level definitions in types: a constructor with an Int field, a structural function, and a method at a known instance.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapUniversalPromotion where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data Nat = Z | S Nat

data P = MkP Int

data Q :: P -> Type where
  MkQ :: Q (MkP 3)

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

class Size a where
  size :: a -> Nat

instance Size Bool where
  size True = S Z
  size False = Z

q :: Q (MkP 3)
q = MkQ

r :: plus (size True) (S Z) :~: S (S Z)
r = Refl
