{-# LANGUAGE DependentTypes, SizedTypes, TypeFamilies #-}
module SizedExtInspectFail where

import GHC.Size

-- Parametric non-inspection of ExtSize: matching Infty or Fin i is forbidden (GHC-92853).
type family InspectInfty (s :: ExtSize) where
  InspectInfty Infty = Int

type family InspectFin (s :: ExtSize) where
  InspectFin (Fin i) = Int
