{-# LANGUAGE DependentTypes, StandaloneKindSignatures #-}
-- Provider module for RetainedResultExplicitForall: tests explicit outer
-- universal foralls and implicit outer parameters under late existential
-- foralls with retained constructor results across module boundaries.
module RetainedResultExplicitForallLib
  ( Nat (..)
  , plus (..)
  , Box (..)
  , Ix (..)
  , W2s (..)
  , W2i (..)
  , WRev (..)
  , N (..)
  , M (..)
  , ExCon (..)
  , CtxCon (..)
  , FixCon (..)
  , Fin (..)
  , AtZ (..)
  ) where

import Data.Kind (Type)

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

data Box (a :: Type) = MkBox a
data Ix (n :: Nat) = MkIx

data W2s (a :: Type) (n :: Nat) where
  MkW2s :: forall (a :: Type). foreach (s :: Nat) -> Box a -> W2s a s

data W2i (a :: Type) (n :: Nat) where
  MkW2i :: forall {a :: Type}. foreach (s :: Nat) -> Box a -> W2i a s

data WRev (a :: Type) (b :: Type) (n :: Nat) where
  MkWRev :: forall (b :: Type) (a :: Type). foreach (s :: Nat) -> Box a -> Box b -> WRev a b s

data N (f :: Nat -> Type) (n :: Nat) where
  N2 :: foreach (s :: Nat) -> forall (a :: Nat) (b :: Nat). (s ~ plus a b) => f a -> f b -> N f s

data M (f :: Nat -> Type) (n :: Nat) where
  M2 :: forall {f :: Nat -> Type}. foreach (s :: Nat) -> forall (a :: Nat) (b :: Nat). (s ~ plus a b) => f a -> f b -> M f s

-- Explicit outer quantifiers with existentials, leading contexts, fixed erased
-- result indices, and unused retained fields with ground kind transport.
data ExCon (a :: Type) (n :: Nat) where
  MkEx :: forall (a :: Type) (b :: Type). foreach (s :: Nat) -> Box b -> ExCon a s

data CtxCon (a :: Type) (n :: Nat) where
  MkCtx :: forall (a :: Type). Eq a => foreach (s :: Nat) -> Box a -> CtxCon a s

data FixCon (a :: Type) (n :: Nat) where
  MkFix :: forall (a :: Type). foreach (s :: Nat) -> Box a -> FixCon Int s

data Fin (n :: Nat) where
  FZ :: forall n. Fin ('S n)

type AtZ :: forall (n :: Nat) -> Fin n -> Type
data AtZ n i where
  AtZ :: foreach (m :: Nat) -> forall (i :: Fin ('S 'Z)) -> AtZ ('S 'Z) i
