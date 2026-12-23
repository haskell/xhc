{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module PartialPromotedCtorIfaceDefs (
    Nat (..),
    T (..),
    Step (..),
    TStep (..),
    Star (..),
    starImage,
    liftNode,
) where

import Data.Kind (Type)
import GHC.Matchability (Matchability)

data Nat = Z | S Nat

data T = Node Nat Nat

type Step :: Nat -> Nat -> Type
data Step a b where
    StepZ :: Step Z Z

type Star :: (a -> a -> Type) -> a -> a -> Type
data Star r a b where
    StarRefl :: Star r a a
    StarStep :: r a b -> Star r b c -> Star r a c

starImage ::
    forall {a} {b} {m :: Matchability} {r :: a -> a -> Type} {s :: b -> b -> Type} (f :: a %m -> b) {x :: a} {y :: a}.
    (forall {u :: a} {v :: a}. r u v -> s (f u) (f v)) ->
    Star r x y ->
    Star s (f x) (f y)
starImage _ StarRefl = StarRefl
starImage g (StarStep p rest) = StarStep (g p) (starImage @f g rest)

type TStep :: T -> T -> Type
data TStep a b where
    TStepNode :: Step x y -> TStep (Node t x) (Node t y)

liftNode ::
    foreach (t :: Nat) ->
    Star Step x y ->
    Star TStep (Node t x) (Node t y)
liftNode t s = starImage @(Node t) TStepNode s
