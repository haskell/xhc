{-# LANGUAGE DependentTypes #-}
-- The rule is on a helper in an operand, not on the head of the call.
module NativeClosedCallRuleOperand where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedRuleHelper (h)
import NativeClosedRuleId (polyId)
import NativeClosedRuleNat (Nat (..), One)

t :: polyId (h One) :~: One
t = Refl
