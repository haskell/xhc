{-# LANGUAGE DependentTypes #-}
-- No rule on polyId or rname is visible, so -O1 accepts the closed call.
module NativeClosedCallRuleControl where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedRuleId (polyId (..))
import NativeClosedRuleName (rname (..))
import NativeClosedRuleNat (Nat (..), One)

t :: polyId (rname One) :~: One
t = Refl
