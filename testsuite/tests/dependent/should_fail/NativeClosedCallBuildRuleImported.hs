{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- An imported user rule for build can change the value of a closed call of
-- map, because the boot rule "map" rewrites the call to build. So GHC
-- refuses the closed call.
-- See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
module NativeClosedCallBuildRuleImported where

import Data.Type.Equality ((:~:) (Refl))
import NativePreludeBuildRuleProv ()

closedMap :: map not [True, False] :~: [False, True]
closedMap = Refl
