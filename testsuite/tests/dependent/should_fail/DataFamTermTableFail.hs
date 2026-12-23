{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, TypeFamilies #-}

module DataFamTermTableFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import DataFamTermTableLib

rigid :: forall (x :: DF Bool) (n :: Nat). f x n :~: n
rigid = Refl

partial :: forall (n :: Nat). missing DT n :~: n
partial = Refl

unresolved :: forall (a :: Type) (x :: DF a) (n :: Nat). unknown x n :~: n
unresolved = Refl

rigidField :: forall (b :: Bool) (n :: Nat). strict (DIJ b) n :~: n
rigidField = Refl
