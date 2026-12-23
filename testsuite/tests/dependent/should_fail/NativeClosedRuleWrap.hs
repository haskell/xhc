{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fno-enable-rewrite-rules #-}
-- The unfolding of nwrap exposes the call that the rule rewrites.
module NativeClosedRuleWrap (nwrap (..)) where

import NativeClosedRuleId (polyId)
import NativeClosedRuleName (rname)
import NativeClosedRuleNat (Nat)

nwrap :: Nat -> Nat
nwrap k = polyId (rname k)
{-# INLINE nwrap #-}
