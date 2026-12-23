{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
{-# OPTIONS_GHC -fdefer-typed-holes #-}
module HoleFitPluginCandOrderDep where

import HoleFitPluginCandOrderProv (IsZ, Nat (Z))

depHole :: IsZ 'Z
depHole = _
