{-# LANGUAGE DependentTypes #-}
-- The rule is on a callback of the composition.
module NativeClosedCallRuleCallback where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedRuleHelper (hR, succN)
import NativeClosedRuleNat (Nat (..), One)

t :: (succN . hR) Zero :~: One
t = Refl
