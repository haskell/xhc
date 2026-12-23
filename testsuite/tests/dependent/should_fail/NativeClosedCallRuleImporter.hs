{-# LANGUAGE DependentTypes #-}
-- This module sees a rule that changes the value of the closed call in
-- the signature of t. So it must not use the evidence t.
module NativeClosedCallRuleImporter where

import Data.Type.Equality ((:~:))
import NativeClosedRuleNat (One)
import NativeClosedRuleOrphan ()
import NativeClosedRuleProof (t)

u :: One :~: One
u = t
