{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Types in this module use pick, pickOr and substTm. pick and pickOr have
-- a visible foreach argument. The typechecker builds their tables before
-- it checks the types that use them.
module ForeachEarlyTable where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Sort = STy | SE

data Tm (s :: Sort) where
  Var :: foreach (s :: Sort) -> Nat -> Tm s
  Leaf :: Nat -> Tm s

data Repl = Repl (Tm STy) (Tm SE)

pick :: foreach (s :: Sort) -> Repl -> Tm s
pick STy (Repl a _) = a
pick SE (Repl _ e) = e

pickOr :: foreach (s :: Sort) -> Repl -> Maybe Nat -> Tm s
pickOr _ _ (Just y) = Leaf y
pickOr s r Nothing = pick s r

substTm :: forall {s :: Sort}. Repl -> Tm s -> Tm s
substTm r (Var s x) = pickOr s r Nothing
substTm _ (Leaf y) = Leaf y

pickHere :: forall (a :: Tm STy) (e :: Tm SE). pick STy ('Repl a e) :~: a
pickHere = Refl

pickOrHere :: forall (a :: Tm STy) (e :: Tm SE). pickOr SE ('Repl a e) Nothing :~: e
pickOrHere = Refl

substHere :: forall (a :: Tm STy) (e :: Tm SE) (x :: Nat). substTm ('Repl a e) ('Var SE x) :~: e
substHere = Refl
