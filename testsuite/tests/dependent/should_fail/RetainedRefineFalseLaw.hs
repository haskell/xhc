{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- A branch Given must not prove a false law.
module RetainedRefineFalseLaw where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib

-- sizeTm ('Var x) is S Z, and sizeTm ('Con k as) is S (sizeArgs as).
-- Neither is Z.
sizeZero :: forall (n :: Nat). foreach (t :: Tm n) -> sizeTm t :~: Z
sizeZero t = case t of
  Var _ -> Refl
  Con _ _ -> Refl

-- isVar ('Con k as) is False.
conIsVar :: forall (n :: Nat). foreach (t :: Tm n) -> isVar t :~: True
conIsVar t = case t of
  Var _ -> Refl
  Con _ _ -> Refl
