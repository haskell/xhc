{-# LANGUAGE DependentTypes #-}
module NativeClosedRuleName (rname (..)) where

import NativeClosedRuleNat (Nat)

rname :: Nat -> Nat
rname n = n
{-# NOINLINE rname #-}
