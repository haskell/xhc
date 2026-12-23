{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- See NativePreludeBuildRule.
module NativePreludeBuildRuleProv () where

import GHC.Exts (build)

{-# RULES "build/drop" forall (g :: forall b. (Bool -> b -> b) -> b -> b). build g = [] #-}
