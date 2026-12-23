{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, GADTs #-}
module SizedExtCoerceFail where

import Data.Coerce (coerce)
import GHC.Size

data SList (s :: ExtSize) a where
  SNil  :: forall (s :: ExtSize) a. SList s a
  SCons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> SList (Fin j) a -> SList s a

-- Data.Coerce.coerce cannot shrink or widen ExtSize (mandatory Nominal role).
badCoerceExt :: forall (i :: Size) a. SList Infty a -> SList (Fin i) a
badCoerceExt = coerce
