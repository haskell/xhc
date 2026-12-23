{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
module IndexedInlinedHelper where

import Data.Type.Equality ((:~:) (Refl))
import IndexedInlinedHelperLib

sizeTB :: forall (n :: Nat) (u :: U n). sizeT (TB u) :~: S (sizeU u)
sizeTB = Refl

sizeTBA :: forall (n :: Nat). sizeT (TB UA :: T n) :~: S Z
sizeTBA = Refl

sizeCon :: forall (n :: Nat) (k :: Nat) (as :: Args (arity k) n). sizeTm (Con k as) :~: S (sizeArgs as)
sizeCon = Refl

sizeConNil :: forall (n :: Nat). sizeTm (Con Z ANil :: Tm n) :~: S Z
sizeConNil = Refl
