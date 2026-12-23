{-# LANGUAGE GADTs, DataKinds, KindSignatures #-}
-- A module without DependentTypes gets no -Wimplicit-function-quantification.
-- See Note [Implicitly quantified functions] in GHC.Tc.Gen.HsType.
module NativeImplicitFunctionH2010 where

data N = Z | S N

data P (n :: N) where
  MkP :: P n

claim :: P (double Z) -> P (double Z)
claim p = p
