{-# LANGUAGE DependentTypes #-}

-- 'steps', 'k' and 'm' match nested constructors on a retained argument.
-- GHC must not report inaccessible code for constructors that the user
-- did not write, or for copies of equations. 'steps' and the first
-- equation of 'm' are reachable. GHC must still report the constructors
-- that the user wrote: TVar in the first equation of 'k' and in the second
-- equation of 'm'.
module NativeGeneratedInaccessible where

import Data.Kind (Type)

data E = Var | Lam E | App E E

type Ty :: E -> Type
data Ty e where
  TVar :: Ty Var
  TLam :: Ty (Lam b)
  TApp :: Ty f -> Ty (App f a)

type Step :: E -> E -> Type
data Step e e' where
  Beta :: Step (App (Lam b) a) b
  AppL :: Step f f' -> Step (App f a) (App f' a)

steps :: foreach (e :: E) -> Ty e -> Step e e' -> Int
steps (App (Lam _) _) (TApp TLam) Beta = 0
steps (App f _) (TApp d) (AppL s) = 1 + steps f d s
steps Var _ s = case s of {}
steps (Lam _) _ s = case s of {}

k :: foreach (e :: E) -> Ty e -> Int
k (App (Lam _) _) (TApp TVar) = 1
k (App (Lam _) _) (TApp TLam) = 2
k _ _ = 3

m :: foreach (e :: E) -> Ty e -> Ty e -> Int
m (App (Lam _) _) _ (TApp TLam) = 0
m (App (Lam _) _) (TApp _) (TApp TVar) = 1
m _ _ _ = 2
