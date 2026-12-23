{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Another module reduces the tables of GadtFixedIndexTableLib.
module GadtFixedIndexTable where

import Data.Type.Equality ((:~:) (Refl))
import GadtFixedIndexTableLib

mkVarRefl :: forall (y :: Nat). mkVar y :~: TVar y
mkVarRefl = Refl

mkVarCaseZero :: mkVarCase Z :~: TVar Z
mkVarCaseZero = Refl

mkVarCaseSucc :: forall (y :: Nat). mkVarCase (S y) :~: TVar y
mkVarCaseSucc = Refl

renVar :: forall (x :: Nat) (y :: Nat). ren (TVar x) y :~: TVar y
renVar = Refl

mkPlainRefl :: forall (y :: Nat). mkPlain y :~: MkPlain y
mkPlainRefl = Refl

mkLocalSucc :: forall (y :: Nat). mkLocalCase (S y) :~: TVar y
mkLocalSucc = Refl
