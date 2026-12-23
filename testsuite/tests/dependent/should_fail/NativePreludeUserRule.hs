{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
-- An imported user rule on map can change the value of a call of map, so
-- GHC refuses the proof and names the rule.
-- See Note [Rewrite rules and final-Core tables] in GHC.Tc.Gen.SourceTable.
module NativePreludeUserRule where

import Data.List (List)
import Data.Type.Equality ((:~:) (Refl))
import NativePreludeUserRuleProv ()

mapCons :: forall (f :: Bool -> Bool) (x :: Bool) (xs :: List Bool).
           map f (x : xs) :~: (f x : map f xs)
mapCons = Refl
