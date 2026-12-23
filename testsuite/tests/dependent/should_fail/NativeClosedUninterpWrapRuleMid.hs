{-# LANGUAGE DataKinds, DependentTypes, TypeFamilies, TypeOperators, UndecidableInstances #-}
module NativeClosedUninterpWrapRuleMid (Wrap, IdB, pub) where

import Data.Type.Equality ((:~:)(..))
import NativeClosedUninterpWrapRuleProv (userFn (..))

type family IdB (b :: Bool) :: Bool where
  IdB b = b

type family Wrap (b :: Bool) :: Bool where
  Wrap b = userFn b

-- First binding in simplifyTop reduces Wrap (IdB True) through U:userFn True.
-- Enclosing family reductions that invoke tryClosedUninterpFam must not enter
-- inert_famapp_cache, so pub below still records its SourceProofRule on userFn.
priv :: Wrap (IdB True) :~: True
priv = Refl

pub :: Wrap (IdB True) :~: True
pub = Refl
