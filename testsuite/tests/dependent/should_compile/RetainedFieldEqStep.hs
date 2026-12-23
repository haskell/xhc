{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- Eisenberg (2016), §3.1: constructors with an equality constraint after a
-- runtime field. StepResult is the thesis declaration over typed
-- expressions. AStepResult has the same form over arithmetic expressions,
-- and astep uses the equalities that its matches supply.
module RetainedFieldEqStep where

import Data.Kind (Type)
import Data.List (List)

data Ty = Unit | Arr Ty Ty

data Elem :: List Ty -> Ty -> Type where
  EZ :: Elem (x : xs) x
  ES :: Elem xs x -> Elem (y : xs) x

data Expr :: List Ty -> Ty -> Type where
  Var :: Elem ctx ty -> Expr ctx ty
  Lam :: Expr (arg : ctx) res -> Expr ctx (Arr arg res)
  App :: Expr ctx (Arr arg res) -> Expr ctx arg -> Expr ctx res
  TT  :: Expr ctx Unit

data Val :: Ty -> Type where
  LamVal :: Expr [arg] res -> Val (Arr arg res)
  TTVal  :: Val Unit

-- A stand-in for beta reduction, which needs substitution.
apply :: Val (Arr arg res) -> Expr [] arg -> Expr [] res
apply (LamVal _) _ = undefined

eval :: Expr [] ty -> Val ty
eval (Var v) = case v of {}
eval (Lam body) = LamVal body
eval (App e1 e2) = eval (apply (eval e1) e2)
eval TT = TTVal

data StepResult :: Expr [] ty -> Type where
  Stepped :: foreach (e' :: Expr [] ty) -> (eval e ~ eval e') => StepResult e
  Value   :: foreach (v :: Val ty) -> (eval e ~ v) => StepResult e

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data AExpr = Lit Nat | Add AExpr AExpr

aeval :: AExpr -> Nat
aeval (Lit n) = n
aeval (Add a b) = plus (aeval a) (aeval b)

data AStepResult (e :: AExpr) where
  AStepped :: foreach (e' :: AExpr) -> (aeval e ~ aeval e') => AStepResult e
  AValue   :: foreach (v :: Nat) -> (aeval e ~ v) => AStepResult e

astep :: foreach (e :: AExpr) -> AStepResult e
astep (Lit n) = AValue n
astep (Add e1 e2) = case astep e1 of
  AStepped e1' -> AStepped (Add e1' e2)
  AValue v -> case astep e2 of
    AStepped e2' -> AStepped (Add (Lit v) e2')
    AValue w -> AValue (plus v w)
