{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- An equation must not use the induction hypothesis of a field of the
-- other argument.
module RetainedRefineWrongFieldEqn where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib

lawArgs :: forall (m :: Nat) (n :: Nat). foreach (as :: Args m n) -> sizeArgs (shiftArgs as) :~: sizeArgs as
lawArgs _ = undefined

lawCross :: forall (n :: Nat). foreach (t :: Tm n) (u :: Tm n) -> sizeTm (shiftTm t) :~: sizeTm t
lawCross (Var _) _ = Refl
lawCross (Con _ _) (Var _) = undefined
lawCross (Con _ _) (Con _ bs) = case lawArgs bs of
  Refl -> Refl
