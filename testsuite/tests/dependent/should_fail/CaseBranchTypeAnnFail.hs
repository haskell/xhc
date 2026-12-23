{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- A false type annotation in a dependent case branch must still fail.
module CaseBranchTypeAnnFail where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib

isZ :: Nat -> Bool
isZ Z     = True
isZ (S _) = False

badNat :: foreach (t :: Nat) -> Bool
badNat t = case t of
  Z   -> case (Refl :: isZ t :~: False) of Refl -> True
  S _ -> True

badTm :: forall (n :: Nat). foreach (t :: Tm n) -> Bool
badTm t = case t of
  Var _   -> True
  Con _ _ -> case (Refl :: sizeTm t :~: Z) of Refl -> True
