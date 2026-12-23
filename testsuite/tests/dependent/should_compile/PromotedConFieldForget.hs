{-# LANGUAGE DependentTypes #-}
-- A matchable function is accepted at an unmatchable field of a promoted
-- data constructor.
-- See Note [Matchability forgetfulness in visible type applications]
-- in GHC.Tc.Gen.HsType.
module PromotedConFieldForget where

import Data.Type.Equality ((:~:) (..))
import GHC.Matchability (M)

data Nat = Z | S Nat

data F (n :: Nat) where
  FLeaf :: F n
  FNode :: foreach (g :: Nat -> Nat) -> F n -> F n

applyF :: forall {n :: Nat}. F n -> Nat
applyF FLeaf = Z
applyF (FNode g _) = g Z

-- | A promoted data constructor in a retained field.
viaCon :: applyF (FNode S (FLeaf @Z)) :~: S Z
viaCon = Refl

k :: (Nat -> Nat) -> Bool -> Nat
k f True = f Z
k _ False = Z

-- | A binder of a type synonym in a retained field. The synonym has no
-- standalone kind signature, so g is a TyVarTv during kind inference.
type ViaVar (g :: Nat %M -> Nat) = FNode g (FLeaf @Z)

viaVar :: forall (g :: Nat %M -> Nat). applyF (ViaVar g) :~: g Z
viaVar = Refl

-- | A binder of a type synonym at a parameter of a promoted term function.
type ViaParam (g :: Nat %M -> Nat) (b :: Bool) = k g b

viaParam :: forall (g :: Nat %M -> Nat). ViaParam g True :~: g Z
viaParam = Refl
