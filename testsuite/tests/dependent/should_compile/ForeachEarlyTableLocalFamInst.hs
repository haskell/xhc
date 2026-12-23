{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}
-- Regression test: a visible-foreach function referenced from a class instance
-- method must not move into early batch B0 when its signature mentions an
-- imported open type family that has a local type instance in B1.
module ForeachEarlyTableLocalFamInst (PairHom(..), UnitHom(..), pairCompSpec, unitWrapEq, useWrapEq) where

import Data.Type.Equality ((:~:)(..))
import ForeachEarlyTableLocalFamInstLib

data PairHom (a :: Nat) (b :: Nat) = MkPairHom Nat Nat

type family PairFst (p :: PairHom a b) :: Nat where
  PairFst (MkPairHom x _) = x

type family PairSnd (p :: PairHom a b) :: Nat where
  PairSnd (MkPairHom _ y) = y

type instance CompTag PairHom a b c g f = MkPairHom (PairFst f) (PairSnd g)

pairCompSpec :: forall {a :: Nat} {b :: Nat} {c :: Nat}.
                foreach (g :: PairHom b c) ->
                foreach (f :: PairHom a b) ->
                Inspect (CompTag PairHom a b c g f)
pairCompSpec (MkPairHom _ y) (MkPairHom x _) = Reveal (MkPairHom x y) Refl

instance HasComp PairHom where
  compSpec = pairCompSpec

-- Signature mentions only UnitHom and WrapEq (no local closed families and no
-- direct mention of CompTag); WrapEq's constructor uses CompTag, so unitWrapEq
-- must also stay in B1.
data UnitHom (a :: Nat) (b :: Nat) = UnitMor

type instance CompTag UnitHom a b c _ _ = UnitMor

unitWrapEq :: forall {a :: Nat} {b :: Nat} {c :: Nat}.
              foreach (g :: UnitHom b c) ->
              foreach (f :: UnitHom a b) ->
              WrapEq UnitHom a b c g f UnitMor
unitWrapEq UnitMor UnitMor = MkWrapEq Refl

useWrapEq :: WrapEq UnitHom Z Z Z UnitMor UnitMor UnitMor
useWrapEq = unitWrapEq UnitMor UnitMor
