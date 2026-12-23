{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, TypeFamilies, NoListTuplePuns #-}

-- The calls stay stuck.
module DataFamLargeElimFail where

import Data.Type.Equality ((:~:) (Refl))
import DataFamLargeElimFailLib

-- The argument is rigid.
rX :: forall (x :: DF Bool). g x :~: Int
rX = Refl

-- The field is rigid.
rU :: forall (b :: Bool). g (DU b) :~: Bool
rU = Refl

rM :: gm (DU True) :~: Int
rM = Refl

-- The term call forces the strict field.
rS :: forall (b :: Bool). gs (DSJ b) :~: Bool
rS = Refl

-- The matched column is rigid.
rK :: forall (b :: Bool). k DT b :~: Int
rK = Refl
