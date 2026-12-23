{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies, DataKinds, GADTs, PolyKinds #-}
-- Unproved GADT indices and non-matching open-family carrier types must still
-- be rejected cleanly as retained arguments.
module RetainedGadtCastConArgFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Zero | Succ Nat

data PreorderMor (m :: Nat) (n :: Nat) where
  PreId :: forall {x :: Nat}. PreorderMor x x

data Inspect (target :: a) where
  Reveal :: forall {a :: Type} {target :: a}. foreach (v :: a) -> (v :~: target) -> Inspect target

badPreId :: forall {m :: Nat} {n :: Nat} {p :: PreorderMor m n}. Inspect p
badPreId = Reveal PreId Refl

type family SCarrier (s :: Type) :: Type
data DiscreteSetoid (a :: Type)
type instance SCarrier (DiscreteSetoid a) = a

badTuple :: forall {d :: Type}. foreach (e :: d) -> Inspect (e :: SCarrier (DiscreteSetoid d))
badTuple e = Reveal (e, e) Refl
