{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- A function with a retained argument that is the index of its result
-- (`pick :: foreach (s :: Sort) -> Repl -> Tm s`). An equation returns a
-- field with a fixed index of a plain record. The index of Tm is phantom,
-- so at -O1 the Simplifier changes the cast of the result, and the rows
-- come from desugared Core. pickT is the same function with an ordinary
-- sort argument and a plain result.
module RetainedSortPickLib (
    Nat (..),
    Sort (..),
    Tm (..),
    Repl (..),
    pick (..),
    T (..),
    ReplT (..),
    pickT (..),
) where

data Nat = Z | S Nat

data Sort = STy | SE

data Tm (s :: Sort) where
    Leaf :: Nat -> Tm s

data Repl = Repl (Tm STy) (Tm SE)

pick :: foreach (s :: Sort) -> Repl -> Tm s
pick STy (Repl a _) = a
pick SE (Repl _ e) = e

data T = TA Nat | TB Nat

data ReplT = ReplT T T

pickT :: Sort -> ReplT -> T
pickT STy (ReplT a _) = a
pickT SE (ReplT _ e) = e
