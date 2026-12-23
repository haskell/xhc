{-# LANGUAGE DependentTypes, GADTs, NoListTuplePuns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns -Werror=non-positive-datatypes #-}

-- Positive strict-positivity regressions for higher-order GADT containers:
-- 1. Partially applied recursive and mutually recursive TyCons passed as
--    a container relation parameter (FieldStep).
-- 2. Non-recursive polymorphic GADTs with first-order existential List
--    indices mentioning FieldStep (FieldProgress, LazyTail).
module TotalityHigherOrderContainerPositivity where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data Tag = TagLazy | TagPrim

data Lit = LitA | LitB

data Term = TLit Lit | TCon (List Tag) (List Term)

data Is (x :: a) where
  Is :: foreach (y :: a) -> Is y

type FieldStep :: forall a. (Lit -> a) -> (a -> a -> Type) -> List Tag -> List a -> List a -> Type
data FieldStep lit red ord es es' where
  FieldHere :: red x x' -> FieldStep lit red (TagPrim : ord) (x : xs) (x' : xs)
  FieldPastPrim :: FieldStep lit red ord xs ys -> FieldStep lit red (TagPrim : ord) (lit l : xs) (lit l : ys)
  FieldPastLazy :: FieldStep lit red ord xs ys -> FieldStep lit red (TagLazy : ord) (e : xs) (e : ys)

-- 1a. Direct partially applied recursive TyCon (0 of 2 args).
type RStep :: Term -> Term -> Type
data RStep e e' where
  RSConField :: FieldStep TLit RStep ord es fs -> RStep (TCon ord es) (TCon ord fs)

-- 1b. Mutually recursive partially applied TyCon (1 of 3 args).
type PrimRed :: Bool -> Term -> Term -> Type
data PrimRed flag e e' where
  FieldReduces :: Step flag e e' -> PrimRed flag e e'

type Step :: Bool -> Term -> Term -> Type
data Step flag e e' where
  SConField :: FieldStep TLit (PrimRed flag) ord es fs -> Step flag (TCon ord es) (TCon ord fs)

-- 2a. Non-recursive polymorphic GADT with existential List index.
type FieldProgress :: forall a. (Lit -> a) -> (a -> a -> Type) -> List Tag -> List a -> Type
data FieldProgress lit red ord es where
  NextField :: Is xs -> FieldStep lit red ord es xs -> FieldProgress lit red ord es

-- 2b. Non-recursive polymorphic GADT with existential tail index.
type LazyTail :: forall a. (Lit -> a) -> (a -> a -> Type) -> a -> List a -> List a -> Type
data LazyTail lit red x xs fs where
  LazyTail :: FieldStep lit red ord xs ys -> LazyTail lit red x xs (x : ys)

{-# TOTAL stepRefl #-}
stepRefl :: Step flag e e' -> e :~: e -> e :~: e
stepRefl (SConField _) Refl = Refl

{-# TOTAL rstepRefl #-}
rstepRefl :: RStep e e' -> e :~: e -> e :~: e
rstepRefl (RSConField _) Refl = Refl

{-# TOTAL progressRefl #-}
progressRefl :: FieldProgress lit red ord es -> es :~: es -> es :~: es
progressRefl (NextField _ _) Refl = Refl

{-# TOTAL pastLazy #-}
pastLazy :: FieldStep lit red (TagLazy : ord) (x : xs) fs -> LazyTail lit red x xs fs
pastLazy (FieldPastLazy s) = LazyTail s
