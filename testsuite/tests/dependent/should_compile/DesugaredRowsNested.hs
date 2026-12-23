{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

module DesugaredRowsNested where

import Data.Type.Equality ((:~:) (Refl))
import DesugaredRowsNestedLib

sizeCon :: forall (n :: Nat) (as :: Args 'Z n). sizeTm2 ('Con 'Z as) :~: sizeArgs as
sizeCon = Refl

nullaryCon :: forall (n :: Nat). isNullary2 ('Con @n 'Z 'ANil) :~: 'True
nullaryCon = Refl

nullaryVar :: forall (n :: Nat) (x :: Nat). isNullary2 ('Var @n x) :~: 'False
nullaryVar = Refl
