{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, GADTs, Modifiers, ScopedTypeVariables, SizedTypes, TypeApplications #-}
-- Verify AVW17 Sub-Delay (with k <# j in scope inside Delayed body subtyping)
-- and multi-parameter (>= 5 Size params) covariant size subtyping at -O0 and -O2.
module SizedDelaySub where

import Data.Kind (Type)
import GHC.Matchability (U)
import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

-- AVW17 Sub-Delay: under j = SizeUp m, the fresh k <# SizeUp m entails k <=# m,
-- allowing pointwise widening from SList k a to SList m a.
widenDelayedBody
  :: forall (i :: Size) (m :: Size) a.
     (SizeUp m <=# i) =>
     Delayed i ((\k -> SList k a) :: Size %U -> Type)
  -> Delayed (SizeUp m) ((\_ -> SList m a) :: Size %U -> Type)
widenDelayedBody d = coerceSize d

-- Valid inductive datatype with 6 Size parameters: all 6 must converge to
-- SizeCovariant and support widening via coerceSize.
data Tuple6 (i1 :: Size) (i2 :: Size) (i3 :: Size) (i4 :: Size) (i5 :: Size) (i6 :: Size) a
  = MkTuple6 (SList i1 a) (SList i2 a) (SList i3 a) (SList i4 a) (SList i5 a) (SList i6 a)

widenTuple6
  :: forall (i1 :: Size) (i2 :: Size) (i3 :: Size) (i4 :: Size) (i5 :: Size) (i6 :: Size)
            (j1 :: Size) (j2 :: Size) (j3 :: Size) (j4 :: Size) (j5 :: Size) (j6 :: Size) a.
     (i1 <=# j1, i2 <=# j2, i3 <=# j3, i4 <=# j4, i5 <=# j5, i6 <=# j6) =>
     Tuple6 i1 i2 i3 i4 i5 i6 a
  -> Tuple6 j1 j2 j3 j4 j5 j6 a
widenTuple6 t =
  coerceSize @(Tuple6 i1 i2 i3 i4 i5 i6 a) @(Tuple6 j1 j2 j3 j4 j5 j6 a) t
