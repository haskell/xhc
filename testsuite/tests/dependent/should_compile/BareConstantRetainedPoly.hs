{-# LANGUAGE DataKinds, DependentTypes, ListTuplePuns #-}
module BareConstantRetainedPoly where

import Data.Type.Equality ((:~:)(Refl))

intTwo :: Int
intTwo = 2

emptyList :: forall a. [a]
emptyList = []

pInt :: intTwo :~: 2
pInt = Refl

pList :: emptyList @Bool :~: '[]
pList = Refl

useInt :: foreach (n :: Int) -> (n :~: 2) -> Int
useInt n Refl = n

useList :: forall a. foreach (xs :: [a]) -> (xs :~: '[]) -> [a]
useList xs Refl = xs

okInt :: Int
okInt = useInt intTwo Refl

okList :: [Bool]
okList = useList emptyList Refl
