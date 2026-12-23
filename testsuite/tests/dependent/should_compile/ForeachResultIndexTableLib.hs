{-# LANGUAGE DependentTypes #-}

-- A visible foreach argument that is the index of the result. pick matches
-- a constructor on that argument. pickOr keeps it as a variable and passes
-- it to pick. substTm passes the retained field of Var to pickOr.
-- pickPlain has an ordinary argument and result.
module ForeachResultIndexTableLib
  ( Nat (..), Sort (..), Tm (..), Repl (..), Plain (..), ReplPlain (..)
  , pick (..), pickOr (..), substTm (..), pickPlain (..)
  ) where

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
substTm r (Var s x) = pickOr s r (Just x)
substTm _ (Leaf y) = Leaf y

data Plain = PA Nat | PB Nat

data ReplPlain = ReplPlain Plain Plain

pickPlain :: Sort -> ReplPlain -> Plain
pickPlain STy (ReplPlain a _) = a
pickPlain SE (ReplPlain _ e) = e
