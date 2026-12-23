{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Check that mutually recursive functions over an indexed GADT publish
-- checked source tables across modules.
module MutRecIndexedCert where

import Data.Type.Equality ((:~:) (Refl))
import MutRecIndexedCertDefs

okPoly :: forall a (x :: a). shiftPoly x (PVar x) :~: PVar x
okPoly = Refl

okIdx :: forall (n :: Nat) (x :: Fin n). shiftIdx (IVar x) :~: IVar x
okIdx = Refl
