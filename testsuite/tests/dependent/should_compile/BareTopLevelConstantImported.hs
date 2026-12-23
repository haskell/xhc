{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module BareTopLevelConstantImported where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import BareTopLevelConstantImportedDef (Nat (..), two (..), double (..), secret)

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

pTwo :: two :~: S (S Z)
pTwo = Refl

pDoubleTwo :: double two :~: S (S (S (S Z)))
pDoubleTwo = Refl

vecTwo :: Vec two Char
vecTwo = 'a' :> 'b' :> VNil

useTwo :: foreach (n :: Nat) -> n :~: two -> Int
useTwo _ Refl = 1

okUseTwo :: Int
okUseTwo = useTwo two Refl

useSecret :: foreach (n :: Nat) -> n :~: secret -> Int
useSecret _ Refl = 2

okUseSecret :: Int
okUseSecret = useSecret secret Refl
