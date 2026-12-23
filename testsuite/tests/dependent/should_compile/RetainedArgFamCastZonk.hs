{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, RankNTypes, TypeFamilies, UndecidableInstances #-}
-- Regression test: tcRetainedOperand must zonk dom_co after checking the
-- operand so metavariables filled during operand checking match the zonked
-- function domain in applyTypeToArgs.
module RetainedArgFamCastZonk where

import Data.Kind (Type)

data Wrap (a :: Type) (b :: Type) = MkWrap

type family UnSh (p :: Type) :: Type
type instance UnSh p = p

type family FObj (a :: Type) :: Type
type instance FObj a = UnSh a

data Res (a :: Type) (b :: Type) (g :: Wrap (FObj a) (FObj b)) = MkRes

data IsFull where
  MkIsFull :: (forall (a :: Type) (b :: Type). foreach (g :: Wrap (FObj a) (FObj b)) -> Res a b g) -> IsFull

trigger :: IsFull -> foreach (g :: Wrap Int Int) -> Bool
trigger (MkIsFull full) g = case full g of MkRes -> True
