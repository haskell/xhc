{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
-- The boot rule "map" rewrites a call of map to build, and an imported user
-- rule for build can then change the value of the call. So GHC refuses the
-- proof and names the rule.
-- See Note [Rewrite rules and final-Core tables] in GHC.Tc.Gen.SourceTable.
module NativePreludeBuildRule where

import Data.List (List)
import Data.Type.Equality ((:~:) (Refl))
import NativePreludeBuildRuleProv ()

mapCons :: forall (f :: Bool -> Bool) (x :: Bool) (xs :: List Bool).
           map f (x : xs) :~: (f x : map f xs)
mapCons = Refl
