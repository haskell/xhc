{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
module VerifiedUserRulesLocal where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Types (List)

data Nat = Z | S Nat

double :: Nat -> Nat
double Z = Z
double (S n) = S (S (double n))

{-# RULES "double/zero" double Z = Z #-}
{-# RULES "double/step" forall n. double (S n) = S (S (double n)) #-}

add :: Nat -> Nat -> Nat
add Z m = m
add (S n) m = S (add n m)

{-# RULES "add/zero" forall m. add Z m = m #-}

myNot :: Bool -> Bool
myNot True = False
myNot False = True

{-# RULES "myNot/involution" forall b. myNot (myNot b) = b #-}

{-# RULES "myMap/nil" forall f. map f [] = [] #-}
{-# RULES "myApp/nil" forall xs. [] ++ xs = xs #-}

pDoubleZero :: double Z :~: Z
pDoubleZero = Refl

pDoubleStep :: forall (n :: Nat). double (S n) :~: S (S (double n))
pDoubleStep = Refl

pAddZero :: forall (m :: Nat). add Z m :~: m
pAddZero = Refl

pMyNot :: myNot (myNot True) :~: True
pMyNot = Refl

pMapCons :: forall (f :: Bool -> Bool) (x :: Bool) (xs :: List Bool).
            map f (x : xs) :~: (f x : map f xs)
pMapCons = Refl

pAppendCons :: forall (x :: Bool) (xs :: List Bool) (ys :: List Bool).
               (x : xs) ++ ys :~: (x : (xs ++ ys))
pAppendCons = Refl
