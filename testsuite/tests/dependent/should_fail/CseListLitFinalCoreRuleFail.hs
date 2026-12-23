{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
-- Negative control: when CSE shares a top-level constant `c` that carries an
-- active rewrite rule into `f`, post-Simplifier verification must not keep
-- `f`'s source table and a client using `f` in a type must still be rejected.
module CseListLitFinalCoreRuleFail where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)
import CseListLitFinalCoreRuleProv

lem :: foreach (n :: N) -> f ([] :: List U) n :~: Node [V Z, V Z]
lem _ = Refl
