{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, DerivingStrategies #-}
module DataFamTermTableStockDeriving where

import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

data Unrelated = Amber | Blue
  deriving stock (Eq, Show)

data Another = One | Two deriving (Eq, Show)

data family DF a
data instance DF Bool = DF0 | DF1 Bool

count :: DF Bool -> Nat -> Nat
count DF0 n = n
count (DF1 _) n = S n

open :: forall (b :: Bool) (n :: Nat). count (DF1 b) n :~: S n
open = Refl

realDictionary :: Unrelated -> String
realDictionary u = if u == Amber then show u else "other"

implicitDictionary :: Another -> String
implicitDictionary n = if n == Two then show n else "other"
