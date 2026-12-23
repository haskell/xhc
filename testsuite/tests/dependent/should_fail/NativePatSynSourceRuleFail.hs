{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynSourceRuleFail where

import Data.Type.Equality ((:~:)(..))
import NativePatSynSourceLib

gRhs :: Nat -> Nat
gRhs Z     = Zero
gRhs (S n) = Succ (gRhs n)

{-# RULES "badSucc" forall x. Succ x = Z #-}

badRulePatSyn :: foreach (n :: Nat) -> gRhs (S n) :~: S (gRhs n)
badRulePatSyn _ = Refl
