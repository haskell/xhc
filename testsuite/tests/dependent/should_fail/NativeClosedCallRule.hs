{-# LANGUAGE DependentTypes #-}
-- With rewrite rules, a rule can change the value of the closed call.
module NativeClosedCallRule where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedRuleId (polyId)
import NativeClosedRuleName (rname)
import NativeClosedRuleNat (Nat (..), One)
import NativeClosedRuleOrphan ()

t :: polyId (rname One) :~: One
t = Refl
