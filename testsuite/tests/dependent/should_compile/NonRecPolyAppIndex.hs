{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Check that non-recursive functions whose argument is a polymorphic datatype
-- applied to an indexed type receive a source table.
module NonRecPolyAppIndex where

import Data.Type.Equality ((:~:) (Refl))
import NonRecPolyAppIndexDefs

okPoly :: forall a (x :: a). maybeId (Just x) :~: Just x
okPoly = Refl

okMF :: forall (n :: Nat) (x :: Fin n). maybeFinSuccMF (MFJust x) :~: MFJust (FS x)
okMF = Refl

okId :: forall (n :: Nat) (x :: Fin n). maybeFinId (Just x) :~: Just x
okId = Refl

okSucc :: forall (n :: Nat) (x :: Fin n). maybeFinSucc (Just x) :~: Just (FS x)
okSucc = Refl
