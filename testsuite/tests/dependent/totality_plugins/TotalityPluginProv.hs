{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module TotalityPluginProv
  ( Nat(..)
  , Plus
  , Vec(..)
  , coreTotal
  , nonSctGcd
  , branchSafeHead
  , localCaller
  , fallbackToSecond
  , pluginProof
  ) where

import Data.Type.Equality ((:~:)(..))

data Nat = Zero | Succ Nat

type family Plus (n :: Nat) (m :: Nat) :: Nat where
  Plus 'Zero     m = m
  Plus ('Succ n) m = 'Succ (Plus n m)

data Vec a (n :: Nat) where
  VNil  :: Vec a 'Zero
  VCons :: a -> Vec a n -> Vec a ('Succ n)

-- Built-in core-total function: must remain CoreTotalityProv (never calls plugin).
{-# TOTAL coreTotal #-}
coreTotal :: Nat -> Nat
coreTotal Zero     = Zero
coreTotal (Succ n) = Succ (coreTotal n)

-- Unconditional bottom: classified as NotTotal (must never call plugin).
{-# PARTIAL uncondBottom #-}
uncondBottom :: Nat -> Nat
uncondBottom _ = error "always bottom"

-- Explicit PARTIAL pragma: classified as NotTotal (must never call plugin).
{-# PARTIAL explicitPartial #-}
explicitPartial :: Nat -> Nat
explicitPartial n = explicitPartial n

-- Non-structural Int recursion: SCT yields UnknownTotality, certified by plugin 1.
{-# TOTAL nonSctGcd #-}
nonSctGcd :: Int -> Int
nonSctGcd n
  | n <= 0    = 0
  | otherwise = nonSctGcd (n - 1)

-- Branch-local bottom: multi-branch case stays UnknownTotality, certified by plugin 1.
{-# TOTAL branchSafeHead #-}
branchSafeHead :: [a] -> a
branchSafeHead []      = error "empty"
branchSafeHead (x : _) = x

-- Same-module caller of plugin-certified function: inherits PluginTotalityProv transitively.
{-# TOTAL localCaller #-}
localCaller :: Int -> Int
localCaller n = nonSctGcd n

-- First plugin returns Unknown; second plugin certifies this SCC.
{-# TOTAL fallbackToSecond #-}
fallbackToSecond :: Nat -> Nat
fallbackToSecond Zero     = Zero
fallbackToSecond (Succ n) = fallbackToSecond (Succ n)

-- Zero-payload proof certified by plugin 1: erasable under -ferase-total-proofs.
{-# NOINLINE pluginProof #-}
{-# TOTAL pluginProof #-}
pluginProof :: foreach (n :: Nat) -> Plus n 'Zero :~: n
pluginProof Zero     = Refl
pluginProof (Succ k) = case pluginProof (Succ k) of Refl -> Refl
