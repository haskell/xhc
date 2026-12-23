{-# LANGUAGE DependentTypes, MagicHash, ExplicitNamespaces #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}

-- Regression tests for totality soundness holes:
-- 1. Incomplete local default methods must not be inlined as checked.
-- 2. Same-SCC alias redirection must not drop rewrite-rule obligations.
-- 3. Memory-unsafe Addr# primops and non-literal unpackCString# must be rejected.
-- 4. Rewrite rules on class methods must be rejected.
-- 5. Value-level functions must not call certified large eliminations at runtime.
module TotalitySoundnessHolesFail where

import Data.Kind (Type)
import GHC.Exts (Int#, int2Addr#, unpackCString#)

data Nat = Z | S Nat

-- 1. Incomplete local default method.
class DefC a where
  defOp :: Bool -> a -> a
  defOp True x = x

instance DefC Int

{-# TOTAL defaultPartialBypass #-}
defaultPartialBypass :: Bool -> Int -> Int
defaultPartialBypass = defOp

-- 2. Same-SCC alias with a rewrite rule must not be bypassed by alias redirection.
{-# NOINLINE aliasWithRule #-}
aliasWithRule :: Nat -> Nat
aliasWithRule = aliasBypass

{-# RULES "aliasWithRule/boom" forall n. aliasWithRule n = error "rule" #-}

{-# TOTAL aliasBypass #-}
aliasBypass :: Nat -> Nat
aliasBypass Z     = Z
aliasBypass (S n) = aliasWithRule n

-- 3. Arbitrary Addr# passed to unpackCString# / int2Addr#.
{-# TOTAL addrPrimBypass #-}
addrPrimBypass :: Int# -> String
addrPrimBypass n = unpackCString# (int2Addr# n)

-- 4. Active rewrite rule on a class method.
class RuleC a where
  ruleOp :: a -> a

instance RuleC Bool where
  ruleOp b = b

{-# RULES "ruleOp/boom" forall (b :: Bool). ruleOp b = error "rule" #-}

{-# TOTAL ruleClassOpBypass #-}
ruleClassOpBypass :: Bool -> Bool
ruleClassOpBypass b = ruleOp b

-- 5. Runtime call to a certified large elimination from a value-level function.
tyFun :: Bool -> Type
tyFun True  = type Int
tyFun False = type Bool

{-# TOTAL largeElimCallBypass #-}
largeElimCallBypass :: Bool -> Int
largeElimCallBypass b = case tyFun b of !_ -> 42
