{-# LANGUAGE AllowAmbiguousTypes, GADTs, ScopedTypeVariables, SizedTypes #-}
-- Phase 2a compatibility negative tests: Coercible remains blocked by Nominal
-- Size role, payload mismatches report ordinary type errors (not SizeSub#),
-- and unrelated rigid type variables report ordinary type errors.
module SizedImplicitSubCompatFail where

import Data.Coerce (coerce)
import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

-- 1. Representational Coercible must remain blocked by Nominal Size role.
badCoerce :: forall (i :: Size) (j :: Size). (j <# i) => SList j Int -> SList i Int
badCoerce = coerce

-- 2. Payload mismatch must still report ordinary Int/Bool error (not SizeSub#).
badPayload :: forall (i :: Size) (j :: Size). (j <# i) => SList j Int -> SList i Bool
badPayload xs = xs

-- 3. Unrelated rigid type variables must still report ordinary type mismatch.
badPoly :: a -> b
badPoly x = x
