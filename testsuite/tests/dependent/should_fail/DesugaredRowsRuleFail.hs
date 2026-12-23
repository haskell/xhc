{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

module DesugaredRowsRuleFail where

import Data.Type.Equality ((:~:) (Refl))
import DesugaredRowsRuleLib

sizeNode :: forall (n :: Nat) (t :: R n). sizeR ('RNode 'Z t) :~: 'S (sizeR t)
sizeNode = Refl

countNode :: forall (n :: Nat) (t :: R n). countR ('RNode 'Z t) :~: 'S (countR t)
countNode = Refl

sizeNil :: forall (n :: Nat). sizeTm2 ('Con @n 'Z 'ANil) :~: 'Z
sizeNil = Refl
