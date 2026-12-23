{-# LANGUAGE DependentTypes #-}

-- Constructors with a post-field existential type variable or a strict field
-- after a telescope equality do not get indexed source tables.
module RetainedTeleProofFailLib
  ( Nat (..), Sort (..), Op (..), sortOf (..)
  , ExTm (..), sizeEx (..)
  , StrictTm (..), sizeStrict (..)
  ) where

data Nat = Z | S Nat

data Sort = STy | SE

data Op = OAll | OApp

sortOf :: Op -> Sort
sortOf OAll = STy
sortOf OApp = SE

data ExTm (s :: Sort) where
  ExCon :: foreach (o :: Op) -> forall a. a -> ExTm s

sizeEx :: forall {s :: Sort}. ExTm s -> Nat
sizeEx (ExCon _ _) = Z

data StrictTm (s :: Sort) where
  LazyCon   :: Nat -> StrictTm s
  StrictCon :: foreach (o :: Op) -> (s ~ sortOf o) => !Nat -> StrictTm s

sizeStrict :: forall {s :: Sort}. StrictTm s -> Nat
sizeStrict (LazyCon n) = n
sizeStrict (StrictCon _ n) = n
