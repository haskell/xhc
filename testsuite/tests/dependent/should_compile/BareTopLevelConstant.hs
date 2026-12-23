{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module BareTopLevelConstant where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

two :: Nat
two = S (S Z)

double :: Nat -> Nat
double Z = Z
double (S n) = S (S (double n))

four :: Nat
four = double two

pTwo :: two :~: S (S Z)
pTwo = Refl

pDoubleTwo :: double two :~: S (S (S (S Z)))
pDoubleTwo = Refl

pFour :: four :~: S (S (S (S Z)))
pFour = Refl

vecTwo :: Vec two Char
vecTwo = 'a' :> 'b' :> VNil

useTwo :: foreach (n :: Nat) -> n :~: two -> Int
useTwo _ Refl = 42

okUseTwo :: Int
okUseTwo = useTwo two Refl

okUseTwoLiteral :: Int
okUseTwoLiteral = useTwo (S (S Z)) Refl

intTwo :: Int
intTwo = 2

pIntTwo :: intTwo :~: 2
pIntTwo = Refl
