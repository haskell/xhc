{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- A branch Given names the fields of its own match only.
module RetainedRefineWrongFields where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib

needSize :: forall (n :: Nat) (m :: Nat). foreach (t :: Tm n) (as :: Args m n)
         -> sizeTm t :~: S (sizeArgs as) -> Bool
needSize _ _ Refl = True

-- The Given for t is t ~ 'Con k as. It does not mention bs.
otherFields :: forall (n :: Nat). foreach (t :: Tm n) (u :: Tm n) -> Bool
otherFields t u = case t of
  Var _ -> True
  Con _ _ -> case u of
    Var _ -> True
    Con _ bs -> needSize t bs Refl

-- The Var branch of t does not see the Con branch of u.
crossBranch :: forall (n :: Nat). foreach (t :: Tm n) (u :: Tm n) -> isVar t :~: isVar u
crossBranch t u = case t of
  Var _ -> case u of
    Var _ -> Refl
    Con _ _ -> Refl
  Con _ _ -> case u of
    Var _ -> Refl
    Con _ _ -> Refl
