{-# LANGUAGE DataKinds, DependentTypes #-}
module WithheldBodyCallbackFail where

import Data.Type.Equality ((:~:)(Refl))
import WithheldBodyCallbackFailDef (R (MkR), getA)

-- Withheld record selector getA must not reduce in an importer.
bad :: getA (MkR True) :~: True
bad = Refl
