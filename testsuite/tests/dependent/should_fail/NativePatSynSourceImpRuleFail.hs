{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynSourceImpRuleFail where

import Data.Type.Equality ((:~:)(..))
import NativePatSynSourceLib

{-# RULES "badWeird" Weird = Z #-}

badRuleImported :: foreach (n :: Nat) -> fLib (S n) :~: S (fLib n)
badRuleImported _ = Refl
