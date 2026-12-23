{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, DerivingStrategies, StandaloneDeriving, TypeFamilies #-}
module DataFamTermTableStandaloneStock where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

data Label = Amber | Blue
deriving stock instance Eq Label
deriving stock instance Show Label

data family DF a
data instance DF Bool = D0 | D1 Bool

shape :: DF Bool -> Type
shape D0 = Int
shape (D1 _) = Bool

shapeProof :: shape D0 :~: Int
shapeProof = Refl

count :: DF Bool -> Nat -> Nat
count D0 n = n
count (D1 _) n = S n

open :: forall (b :: Bool) (n :: Nat). count (D1 b) n :~: S n
open = Refl

useDictionary :: Label -> String
useDictionary l = if l == Amber then show l else "other"
