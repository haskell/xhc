{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, TypeFamilies #-}

module DataFamTermTableLocalFail where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data family DF a
data instance DF Bool = DT | DU !Bool

count :: DF Bool -> Nat -> Nat
count DT n = S n
count _ n = n

knownField :: forall (n :: Nat). count (DU False) n :~: n
knownField = Refl

rigid :: forall (x :: DF Bool) (n :: Nat). count x n :~: n
rigid = Refl

rigidField :: forall (b :: Bool) (n :: Nat). count (DU b) n :~: n
rigidField = Refl

partialCount :: DF Bool -> Nat -> Nat
partialCount DT n = n

partial :: forall (n :: Nat). partialCount DT n :~: n
partial = Refl
