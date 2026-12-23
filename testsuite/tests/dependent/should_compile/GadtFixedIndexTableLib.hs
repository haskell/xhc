{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- A GADT constructor that fixes its result index (TVar has the result
-- Tm STy). A function with the same fixed result index applies it. mkVar
-- applies it to its argument, and mkVarCase applies it in each branch. ren
-- gets the index from a pattern match, and mkPlain applies a constructor
-- that does not fix its index.
module GadtFixedIndexTableLib
  ( Nat (..), Sort (..), Tm (..), Plain (..)
  , mkVar (..), mkVarCase (..), ren (..), mkPlain (..), mkLocal (..), mkLocalCase (..)
  ) where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Sort = STy | SE

data Tm (s :: Sort) where
  TVar :: Nat -> Tm STy
  EVar :: Nat -> Tm SE

data Plain (s :: Sort) where
  MkPlain :: Nat -> Plain s

mkVar :: Nat -> Tm STy
mkVar y = TVar y

mkVarCase :: Nat -> Tm STy
mkVarCase Z = TVar Z
mkVarCase (S y) = TVar y

ren :: forall {s :: Sort}. Tm s -> Nat -> Tm s
ren (TVar _) y = TVar y
ren (EVar _) y = EVar y

mkPlain :: Nat -> Plain STy
mkPlain y = MkPlain y

-- The module itself reduces the tables of mkLocal and mkLocalCase. It does
-- not use mkVar or mkVarCase in a type.
mkLocal :: Nat -> Tm STy
mkLocal y = TVar y

mkLocalCase :: Nat -> Tm STy
mkLocalCase Z = TVar Z
mkLocalCase (S y) = TVar y

mkLocalRefl :: forall (y :: Nat). mkLocal y :~: TVar y
mkLocalRefl = Refl

mkLocalCaseZero :: mkLocalCase Z :~: TVar Z
mkLocalCaseZero = Refl
