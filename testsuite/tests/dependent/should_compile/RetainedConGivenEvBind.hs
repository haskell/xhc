{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures, PolyKinds,
             StandaloneKindSignatures, TypeFamilies, TypeOperators #-}
-- Regression test: solve_nom_eq must inline derived Given coercion EvBinds
-- (such as Sym and Nth decompositions) created inside runTcS before
-- discarding the local EvBindsMap, so Core Lint sees every CoVar in scope.
module RetainedConGivenEvBind where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: forall {n :: Nat}. Fin (Succ n)
  FS :: forall {n :: Nat}. Fin n -> Fin (Succ n)

data Pre (m :: Nat) (n :: Nat) where
  PreId :: forall {m :: Nat}. Pre m m

type SuccPre :: forall {m :: Nat} {n :: Nat}. Pre m n -> Pre (Succ m) (Succ n)
type family SuccPre p where
  SuccPre PreId = PreId

data Inspect (x :: a) where
  Reveal :: foreach (y :: a) -> y :~: x -> Inspect x

-- Swapped Given equality (n ~# m) requires Sym decomposition inside solve_nom_eq.
succPreSpec :: forall {m :: Nat} {n :: Nat}. foreach (p :: Pre m n) -> Inspect (SuccPre p)
succPreSpec PreId = Reveal PreId Refl

data ThickView (c :: Fin (Succ n)) (i :: Fin (Succ n)) where
  ThickEq  :: forall {n :: Nat} {c :: Fin (Succ n)}. ThickView c c
  ThickNeq :: forall {n :: Nat} {c :: Fin (Succ n)} {i :: Fin (Succ n)}.
              foreach (j :: Fin n) -> ThickView c i

-- Nested Succ equalities require Nth decomposition inside solve_nom_eq.
thickCase :: forall {n :: Nat}. foreach (c :: Fin (Succ n)) -> foreach (i :: Fin (Succ n)) -> ThickView c i
thickCase FZ FZ = ThickEq
thickCase FZ (FS i) = ThickNeq i
thickCase (FS FZ) FZ = ThickNeq FZ
thickCase (FS (FS _)) FZ = ThickNeq FZ
thickCase (FS _) (FS i) = ThickNeq i
