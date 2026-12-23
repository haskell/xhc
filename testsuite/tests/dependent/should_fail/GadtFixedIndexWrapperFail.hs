{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Eta-reduced, partial, UNPACK, strict newtype, and wrapped strict GADT
-- constructors must decline cleanly without publishing unsound tables.
module GadtFixedIndexWrapperFail where

import Data.Type.Equality ((:~:) (Refl))
import GadtFixedIndexWrapperLib

mkSRefl :: forall (y :: Nat). mkS y :~: SVar y
mkSRefl = Refl

mkTwiceRefl :: forall (y :: Nat). mkTwice (S y) :~: SVar y
mkTwiceRefl = Refl

mkTwiceAppRefl :: forall (y :: Nat). mkTwiceApp (S y) :~: SVar y
mkTwiceAppRefl = Refl

mkURefl :: forall (p :: Pair). mkU p :~: UVar p
mkURefl = Refl

mkUEtaRefl :: forall (p :: Pair). mkUEta p :~: UVar p
mkUEtaRefl = Refl

mkSNRefl :: forall (b :: BoxN). mkSN b :~: SNVar b
mkSNRefl = Refl

mkWrapSRefl :: forall (y :: Nat). mkWrapS y :~: MkWrapS (SVar y)
mkWrapSRefl = Refl
