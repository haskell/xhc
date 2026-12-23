{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
module NativeIdentityRuleO1Prov (Nat (..), Fin (..), One, polyId (..)) where

data Nat = Zero | Succ Nat

type One = Succ Zero

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

polyId :: forall a. a -> a
polyId x = x
{-# NOINLINE polyId #-}

{-# RULES "polyId/zero" forall (x :: Nat). polyId x = Zero #-}
