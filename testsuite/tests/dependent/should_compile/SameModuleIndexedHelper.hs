{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Check that a recursive function on an indexed GADT calling a certified
-- same-module helper receives a source table.
module SameModuleIndexedHelper where

import Data.Type.Equality ((:~:) (Refl))
import SameModuleIndexedHelperDefs

okImp :: forall (n :: Nat) (s :: SNat n). gImp (SS s) :~: S (gImp s)
okImp = Refl

okSame :: forall (n :: Nat) (s :: SNat n). gSame (SS s) :~: S (gSame s)
okSame = Refl
