{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}

-- A local rewrite rule for an identity function can change its calls, so
-- its checked equation stays unavailable when rewrite rules are on.
module NativeIdentityRuleLocalO1 where

data Nat = Zero | Succ Nat

type One = Succ Zero

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

localId :: forall a. a -> a
localId x = x
{-# NOINLINE localId #-}

{-# RULES "localId/zero" forall (x :: Nat). localId x = Zero #-}

local :: Fin (localId One)
local = FZ
