{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- GHC checks the rules of this module after the type signature.
module NativeClosedCallRuleLocal where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedRuleId (polyId)
import NativeClosedRuleName (rname)
import NativeClosedRuleNat (Nat (..), One)

{-# RULES "polyId/rname" forall x. polyId (rname x) = Zero #-}

t :: polyId (rname One) :~: One
t = Refl
