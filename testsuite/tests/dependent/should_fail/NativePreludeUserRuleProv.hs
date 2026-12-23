{-# LANGUAGE NoListTuplePuns #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- See NativePreludeUserRule.
module NativePreludeUserRuleProv () where

{-# RULES "map/drop" forall (f :: Bool -> Bool) xs. map f xs = [] #-}
