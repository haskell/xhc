{-# LANGUAGE DependentTypes #-}
module LocalOrdDefaults where

import Data.Type.Equality ((:~:)(Refl))

data Colour = Red | Green | Blue deriving (Eq, Ord)

derived :: compare Red Blue :~: LT
derived = Refl

smallest :: min Green Blue :~: Green
smallest = Refl

largest :: max Green Red :~: Green
largest = Refl

data Priority = Low | High deriving Eq

instance Ord Priority where
  compare Low Low = EQ
  compare Low High = GT
  compare High Low = LT
  compare High High = EQ
  max _ y = y

reversed :: min Low High :~: High
reversed = Refl

overridden :: max Low High :~: High
overridden = Refl
