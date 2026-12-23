{-# LANGUAGE DependentTypes #-}
-- No rule on polyId is visible here, so GHC accepts the closed call.
module NativeClosedRuleProof (t (..)) where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedRuleId (polyId (..))
import NativeClosedRuleName (rname (..))
import NativeClosedRuleNat (Nat (..), One)

t :: polyId (rname One) :~: One
t = Refl
