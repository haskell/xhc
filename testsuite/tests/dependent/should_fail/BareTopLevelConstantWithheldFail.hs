{-# LANGUAGE DependentTypes #-}
module BareTopLevelConstantWithheldFail where

import Data.Type.Equality ((:~:) (Refl))
import BareTopLevelConstantWithheldFailDef (Nat (..), secret)

-- secret is exported without (..), so its body is withheld and must not unfold.
bad :: secret :~: S (S Z)
bad = Refl
