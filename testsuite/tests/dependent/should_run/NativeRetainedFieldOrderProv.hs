{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- A retained constructor with reordered quantifiers, used from another module.
module NativeRetainedFieldOrderProv where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.List (List)

data Nat = Z | S Nat

toInt :: Nat -> Int
toInt Z = 0
toInt (S n) = 1 + toInt n

type P :: Nat -> Nat -> Type
data P x y where
  MkP :: P x y

type R :: Nat -> Nat -> Type
data R a e where
  MkR :: foreach (v :: Nat) -> P e v -> P a v -> R a e

projR :: R a e -> Nat
projR (MkR v _ _) = v

data Op = I
data Term = Comb Op | App Term Term | Leaf

spine :: Term -> List Term -> Term
spine h [] = h
spine h (a : as) = spine (App h a) as

data Rule (op :: Op) (lhs :: Term) (rhs :: Term) where
  IRule :: Rule I (App (Comb I) a) a

data Split (op :: Op) (args :: List Term) where
  -- The existential lhs occurs before the second universal args.
  Sat :: foreach (rhs :: Term) (rest :: List Term)
      -> Rule op lhs rhs
      -> spine (Comb op) args :~: spine lhs rest
      -> Split op args
  SatExplicit :: forall (op :: Op) (lhs :: Term) (args :: List Term).
                 foreach (rhs :: Term) (rest :: List Term)
              -> Rule op lhs rhs
              -> spine (Comb op) args :~: spine lhs rest
              -> Split op args
