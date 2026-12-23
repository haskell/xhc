{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LogicalTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE SizedTypes #-}
{-# LANGUAGE TypeOperators #-}
module SizedLogicalStratification where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Size
import GHC.TerminationMode (reflectEq)

data SList (s :: ExtSize) a where
  SNil  :: forall (s :: ExtSize) a. SList s a
  SCons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> SList (Fin j) a -> SList s a

-- 1. Sized inductive datatype with bounded Size existential lives at L0.
reflSListFin :: SList (Fin (SizeUp Size0)) Bool -> SList (Fin (SizeUp Size0)) Bool
reflSListFin xs = reflectEq (Refl :: SList (Fin (SizeUp Size0)) Bool :~: SList (Fin (SizeUp Size0)) Bool) xs

-- 2. Sized inductive datatype at Infty lives at L0.
reflSListInf :: SList Infty Bool -> SList Infty Bool
reflSListInf xs = reflectEq (Refl :: SList Infty Bool :~: SList Infty Bool) xs

-- 3. SizeMax expressions infer L0 inside a Rank-1 Size-polymorphic signature (L1).
reflSListMax :: forall (i :: Size) (j :: Size).
                SList (Fin (SizeMax i j)) Bool -> SList (Fin (SizeMax i j)) Bool
reflSListMax xs = reflectEq (Refl :: SList (Fin (SizeMax i j)) Bool :~: SList (Fin (SizeMax i j)) Bool) xs
