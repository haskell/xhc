{-# LANGUAGE DependentTypes, NoListTuplePuns, RankNTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- The boot rule "map" rewrites map not [True, False] to a call of build,
-- and the rule "build/drop" of this module then rewrites that call to [].
-- So the closed call in the type of closedMap gives [False, True], but the
-- term map not [True, False] evaluates to []. GHC refuses the closed call.
--
-- Run check: before GHC refused it, this module compiled at -O1 as module
-- Main with main = case closedMap of Refl -> print (map not [True, False]),
-- and the program printed [].
-- See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
module NativeClosedCallBuildRule where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts (build)

{-# RULES "build/drop" forall (g :: forall b. (Bool -> b -> b) -> b -> b). build g = [] #-}

closedMap :: map not [True, False] :~: [False, True]
closedMap = Refl
