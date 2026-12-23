{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, TypeFamilies #-}

module DataFamTermTable where

import Data.Type.Equality ((:~:) (Refl))
import DataFamTermTableLib

concrete :: forall (n :: Nat). f DT n :~: n
concrete = Refl

field :: forall (n :: Nat). f (DU True) n :~: S n
field = Refl

parameter :: forall (n :: Nat) (b :: Bool). gp (DPC b) n :~: S n
parameter = Refl

polyInstance :: forall (n :: Nat) (b :: Bool). gq (DPC b) n :~: S n
polyInstance = Refl

forcedField :: forall (n :: Nat). strict (DIJ True) n :~: n
forcedField = Refl

universalInstance :: forall (n :: Nat) (b :: Bool). anyInstance (DAJ b) n :~: S n
universalInstance = Refl
