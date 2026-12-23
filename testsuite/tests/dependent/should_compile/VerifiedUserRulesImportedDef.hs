{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
module VerifiedUserRulesImportedDef
  ( Nat (..)
  , double (..)
  , add (..)
  , myNot (..)
  ) where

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
