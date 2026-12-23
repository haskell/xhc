{-# LANGUAGE DataKinds, DependentTypes #-}
module HandWrittenEqNoFabricateFail where

import Data.Type.Equality ((:~:)(Refl))
import HandWrittenEqNoFabricateFailProv (Unit (..))

-- Hand-written Eq must not certify MkUnit == MkUnit ~ True.
bad :: (MkUnit == MkUnit) :~: True
bad = Refl
