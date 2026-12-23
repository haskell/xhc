{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, TypeOperators #-}
module SizedAgda2820Fail where

import Data.Type.Equality ((:~:)(..))
import GHC.Size

-- Agda #2820: distinct size variables must never be equated by irrelevance.
badEq :: forall (i :: Size) (j :: Size). i :~: j
badEq = Refl
