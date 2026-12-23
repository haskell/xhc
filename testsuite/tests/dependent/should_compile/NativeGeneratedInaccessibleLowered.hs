{-# LANGUAGE DependentTypes #-}

-- The GADT arguments of these functions are foreach binders, so GHC
-- compiles their equations to a case tree (desugarDepClauseTree in
-- GHC.Tc.Gen.Match). The Proxy arguments use the binders, so that they
-- stay dependent. Column specialization adds an alternative for each
-- constructor that a variable row covers, and copies the row into it.
-- GHC must not report inaccessible code for these generated alternatives,
-- for example TVar and TApp under Lam in 'steps'. GHC must still report
-- the constructors that the user wrote: TVar in the first equation of
-- 'k', and TVar in the second equation of 'm', in a group whose first row
-- is a copy of a variable row. Each report says "in a case alternative",
-- because the equations go through the case tree.
module NativeGeneratedInaccessibleLowered where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))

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

steps :: foreach (e :: E) -> foreach (t :: Ty e) -> Proxy t -> Step e e' -> Int
steps (App (Lam _) _) (TApp TLam) _ Beta = 0
steps (App f _) (TApp d) _ (AppL s) = 1 + steps f d Proxy s
steps Var _ _ s = case s of {}
steps (Lam _) _ _ s = case s of {}

k :: foreach (e :: E) -> foreach (t :: Ty e) -> Proxy t -> Int
k (App (Lam _) _) (TApp TVar) _ = 1
k (App (Lam _) _) (TApp TLam) _ = 2
k _ _ _ = 3

m :: foreach (e :: E) -> foreach (t :: Ty e) -> foreach (u :: Ty e)
  -> Proxy t -> Proxy u -> Int
m (App (Lam _) _) _ (TApp TLam) _ _ = 0
m (App (Lam _) _) (TApp _) (TApp TVar) _ _ = 1
m _ _ _ _ _ = 2
