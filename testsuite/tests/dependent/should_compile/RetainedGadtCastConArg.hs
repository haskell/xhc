{-# LANGUAGE DependentTypes, TypeFamilies, UndecidableInstances, DataKinds, GADTs, PolyKinds #-}
-- Top-level and nested constructors, tuples, and lists used as retained
-- arguments should resolve when the expected domain normalizes under ambient
-- GADT Givens and type-family axioms.
module RetainedGadtCastConArg where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Zero | Succ Nat

plusNat :: Nat -> Nat -> Nat
plusNat Zero n = n
plusNat (Succ m) n = Succ (plusNat m n)

minusNat :: Nat -> Nat -> Nat
minusNat n Zero = n
minusNat Zero (Succ _) = Zero
minusNat (Succ m) (Succ n) = minusNat m n

data LE (m :: Nat) (n :: Nat) where
  LEZero :: forall {n :: Nat}. LE Zero n
  LESucc :: forall {m :: Nat} {n :: Nat}. LE m n -> LE (Succ m) (Succ n)

data PreorderMor (r :: Nat -> Nat -> Type) (m :: Nat) (n :: Nat) where
  PreId :: forall {r :: Nat -> Nat -> Type} {x :: Nat}. PreorderMor r x x
  PreStep :: forall {r :: Nat -> Nat -> Type} {m :: Nat} {n :: Nat}. r m n -> PreorderMor r m n

data Inspect (target :: a) where
  Reveal :: forall {a :: Type} {target :: a}. foreach (v :: a) -> (v :~: target) -> Inspect target

type PlusLE :: forall {m :: Nat} {n :: Nat}. forall (k :: Nat) -> LE m n -> LE (plusNat k m) (plusNat k n)
type family PlusLE k mn where
  PlusLE Zero mn = mn
  PlusLE (Succ k) mn = LESucc (PlusLE k mn)

type PlusPre :: forall {m :: Nat} {n :: Nat}. forall (k :: Nat) -> PreorderMor LE m n -> PreorderMor LE (plusNat k m) (plusNat k n)
type family PlusPre k p where
  PlusPre _ PreId = PreId
  PlusPre k (PreStep mn) = PreStep (PlusLE k mn)

plusLESpec ::
  forall {m :: Nat} {n :: Nat}.
  foreach (k :: Nat) ->
  foreach (mn :: LE m n) ->
  Inspect (PlusLE k mn)
plusLESpec Zero mn = Reveal mn Refl
plusLESpec (Succ k) mn = case plusLESpec k mn of
  Reveal r Refl -> Reveal (LESucc r) Refl

-- 1. Nullary GADT constructor whose indices match via Given m ~ n under plusNat.
plusPreSpec ::
  forall {m :: Nat} {n :: Nat}.
  foreach (k :: Nat) ->
  foreach (p :: PreorderMor LE m n) ->
  Inspect (PlusPre k p)
plusPreSpec _ PreId = Reveal PreId Refl
plusPreSpec k (PreStep mn) = case plusLESpec k mn of
  Reveal r Refl -> Reveal (PreStep r) Refl

-- Nested GADT-cast constructor inside an ordinary constructor.
plusPreMaybeSpec ::
  forall {m :: Nat} {n :: Nat}.
  foreach (k :: Nat) ->
  foreach (p :: PreorderMor LE m n) ->
  Inspect (Just (PlusPre k p))
plusPreMaybeSpec _ PreId = Reveal (Just PreId) Refl
plusPreMaybeSpec k (PreStep mn) = case plusLESpec k mn of
  Reveal r Refl -> Reveal (Just (PreStep r)) Refl

type MinusLE :: forall {m :: Nat} {n :: Nat}. forall (k :: Nat) -> LE m n -> LE (minusNat m k) (minusNat n k)
type family MinusLE k mn where
  MinusLE Zero mn = mn
  MinusLE (Succ _) LEZero = LEZero
  MinusLE (Succ k) (LESucc mn) = MinusLE k mn

-- 2. Nullary GADT constructor whose index reduces via Given m ~ Zero + source-table minusNat.
minusLESuccSpec ::
  forall {m :: Nat} {n :: Nat}.
  foreach (k :: Nat) ->
  foreach (mn :: LE m n) ->
  Inspect (MinusLE (Succ k) mn)
minusLESuccSpec _ LEZero = Reveal LEZero Refl
minusLESuccSpec k (LESucc mn) = minusLESpec k mn

minusLESpec ::
  forall {m :: Nat} {n :: Nat}.
  foreach (k :: Nat) ->
  foreach (mn :: LE m n) ->
  Inspect (MinusLE k mn)
minusLESpec Zero mn = Reveal mn Refl
minusLESpec (Succ k) mn = minusLESuccSpec k mn

-- Open type family carrier domains (SetoidFun / SetoidHom shapes).
type family SCarrier (s :: Type) :: Type

data DiscreteSetoid (a :: Type)
type instance SCarrier (DiscreteSetoid a) = a

data ProdSetoid (s :: Type) (t :: Type)
type instance SCarrier (ProdSetoid s t) = (SCarrier s, SCarrier t)

data ListSetoid (a :: Type)
type instance SCarrier (ListSetoid a) = [a]

data ExpSetoid (d :: Type) (a :: Type)

data SetoidFun (d :: Type) (a :: Type) where
  SFPairWith :: forall {d :: Type} {a :: Type}. SCarrier a -> SetoidFun d (ProdSetoid (DiscreteSetoid d) a)
  SFConst :: forall {d :: Type} {a :: Type}. SCarrier a -> SetoidFun d a
  SFPost :: forall {d :: Type} {a :: Type} {b :: Type}. SetoidHom a b -> SetoidFun d a -> SetoidFun d b
  SFDiag :: forall {d :: Type} {a :: Type}. SetoidFun d (ExpSetoid d a) -> SetoidFun d a
  SFSingleton :: forall {d :: Type}. SetoidFun d (ListSetoid d)

data SetoidHom (s :: Type) (t :: Type) where
  SetoidExpPost :: forall {d :: Type} {a :: Type} {b :: Type}. SetoidHom a b -> SetoidHom (ExpSetoid d a) (ExpSetoid d b)
  SetoidCurryUnit :: forall {d :: Type} {a :: Type}. SetoidHom a (ExpSetoid d (ProdSetoid (DiscreteSetoid d) a))
  SetoidReaderUnit :: forall {d :: Type} {a :: Type}. SetoidHom a (ExpSetoid d a)
  SetoidReaderJoin :: forall {d :: Type} {a :: Type}. SetoidHom (ExpSetoid d (ExpSetoid d a)) (ExpSetoid d a)

type instance SCarrier (ExpSetoid d a) = SetoidFun d a

type ApplySF :: forall {d :: Type} {a :: Type}. SetoidFun d a -> d -> SCarrier a
type family ApplySF k e where
  ApplySF (SFPairWith x) e = '(e, x)
  ApplySF (SFConst x) _ = x
  ApplySF (SFPost h k) e = ApplySH h (ApplySF k e)
  ApplySF (SFDiag ff) e = ApplySF (ApplySF ff e) e
  ApplySF SFSingleton e = '[e]

type ApplySH :: forall {s :: Type} {t :: Type}. SetoidHom s t -> SCarrier s -> SCarrier t
type family ApplySH h x where
  ApplySH (SetoidExpPost h) k = SFPost h k
  ApplySH SetoidCurryUnit x = SFPairWith x
  ApplySH SetoidReaderUnit x = SFConst x
  ApplySH SetoidReaderJoin ff = SFDiag ff

-- 3. Tuple and list literals directly in Reveal under open family SCarrier.
applySFSpec ::
  forall {d :: Type} {a :: Type}.
  foreach (k :: SetoidFun d a) ->
  foreach (e :: d) ->
  Inspect (ApplySF k e)
applySFSpec (SFPairWith x) e = Reveal (e, x) Refl
applySFSpec (SFConst x) _ = Reveal x Refl
applySFSpec (SFPost h k) e = case applySFSpec k e of
  Reveal ke Refl -> applySHSpec h ke
applySFSpec (SFDiag ff) e = case applySFSpec ff e of
  Reveal ffe Refl -> applySFSpec ffe e
applySFSpec SFSingleton e = Reveal [e] Refl

-- 4-7. Existential GADT, indexed GADT, and vanilla constructors directly in
-- Reveal under open family SCarrier with GADT Givens.
applySHSpec ::
  forall {s :: Type} {t :: Type}.
  foreach (h :: SetoidHom s t) ->
  foreach (x :: SCarrier s) ->
  Inspect (ApplySH h x)
applySHSpec (SetoidExpPost h) k = Reveal (SFPost h k) Refl
applySHSpec SetoidCurryUnit x = Reveal (SFPairWith x) Refl
applySHSpec SetoidReaderUnit x = Reveal (SFConst x) Refl
applySHSpec SetoidReaderJoin ff = Reveal (SFDiag ff) Refl
