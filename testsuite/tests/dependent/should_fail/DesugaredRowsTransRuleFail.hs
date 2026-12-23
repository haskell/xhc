{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

module DesugaredRowsTransRuleFail where

import Data.Type.Equality ((:~:) (Refl))
import DesugaredRowsTransRuleLib
import DesugaredRowsTransRuleMid

stepNode :: forall (n :: Nat). stepR ('RNode 'Z ('RLeaf @n)) :~: 'S 'Z
stepNode = Refl

sizeNil :: forall (n :: Nat). sizeTm2 ('Con @n 'Z 'ANil) :~: 'S 'Z
sizeNil = Refl
