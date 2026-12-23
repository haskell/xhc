{-# LANGUAGE DependentTypes #-}
-- The rule rewrites a call in the unfolding of nwrap.
module NativeClosedCallRuleInline where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedRuleNat (Nat (..), One)
import NativeClosedRuleOrphan ()
import NativeClosedRuleWrap (nwrap)

t :: nwrap One :~: One
t = Refl
