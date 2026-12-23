{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes, RankNTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- A rule of this module for build can change the value of a call of map
-- after the boot rule "map" rewrites the call to build. So GHC refuses the
-- proof.
-- See Note [Rewrite rules and final-Core tables] in GHC.Tc.Gen.SourceTable.
module NativePreludeLocalBuildRule where

import Data.List (List)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts (build)

{-# RULES "build/drop" forall (g :: forall b. (Bool -> b -> b) -> b -> b). build g = [] #-}

mapCons :: forall (f :: Bool -> Bool) (x :: Bool) (xs :: List Bool).
           map f (x : xs) :~: (f x : map f xs)
mapCons = Refl
