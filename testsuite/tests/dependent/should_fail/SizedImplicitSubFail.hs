{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, GADTs, Modifiers, ScopedTypeVariables, SizedTypes, TypeApplications #-}
-- Phase 2a negative tests: wrong-direction implicit subtyping on inductive
-- SList, coinductive Stream, and function arrows must all fail with SizeSub#.
module SizedImplicitSubFail where

import Data.Kind (Type)
import GHC.Matchability (U)
import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a
  = MkStream a (Delayed i ((\j -> Stream j a) :: Size %U -> Type))

-- 1. Wrong-direction inductive shrinking must fail.
badShrinkList :: forall (i :: Size) (j :: Size) a. (j <# i) => SList i a -> SList j a
badShrinkList xs = xs

-- 2. Wrong-direction coinductive widening must fail.
badWidenStream :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream j a -> Stream i a
badWidenStream s = s

-- 3. Wrong-direction function subtyping must fail.
badFnSub :: forall (i :: Size) (j :: Size) a.
            (j <# i) =>
            (SList j a -> Stream j a) -> (SList i a -> Stream i a)
badFnSub f = f
