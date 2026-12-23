{-# LANGUAGE DependentTypes #-}
module NativeClosedRuleId (polyId (..)) where

polyId :: a -> a
polyId x = x
{-# NOINLINE polyId #-}
