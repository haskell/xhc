{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, TypeFamilies #-}

module DataFamTermTableLocal where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data family DF a
data instance DF Bool = DT | DU Bool
data instance DF Int = DI | DJ !Bool

shape :: DF Bool -> Type
shape DT = Int
shape (DU _) = Bool

shapeProof :: shape DT :~: Int
shapeProof = Refl

count :: DF Bool -> Nat -> Nat
count DT n = n
count (DU _) n = S n

openEmpty :: forall (n :: Nat). count DT n :~: n
openEmpty = Refl

openFull :: forall (b :: Bool) (n :: Nat). count (DU b) n :~: S n
openFull = Refl

strictCount :: DF Int -> Nat -> Nat
strictCount DI n = S n
strictCount _ n = n

knownField :: forall (n :: Nat). strictCount (DJ False) n :~: n
knownField = Refl
