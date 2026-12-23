{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- The rule changes the value of a call that a closed call can evaluate.
module NativeClosedRuleOrphan () where

import NativeClosedRuleId (polyId)
import NativeClosedRuleName (rname)
import NativeClosedRuleNat (Nat (..))

{-# RULES "polyId/rname" forall x. polyId (rname x) = Zero #-}
