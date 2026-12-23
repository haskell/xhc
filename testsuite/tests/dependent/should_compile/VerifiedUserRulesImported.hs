{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
module VerifiedUserRulesImported where

import Data.Type.Equality ((:~:) (Refl))
import VerifiedUserRulesImportedDef (Nat (..), double (..), add (..), myNot (..))

pDoubleZero :: double Z :~: Z
pDoubleZero = Refl

pDoubleStep :: forall (n :: Nat). double (S n) :~: S (S (double n))
pDoubleStep = Refl

pAddZero :: forall (m :: Nat). add Z m :~: m
pAddZero = Refl

pMyNot :: myNot (myNot True) :~: True
pMyNot = Refl
